# Builds between the machines (CACHE.md): each sends its own to whichever has room (build-hook.hs), and the
# `builders` take the others', through a login that nix doesn't trust.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  reportPort = 5001;
  machine =
    hostName: builder:
    {
      preferLocalBuildOnly = false;
      supportedFeatures = [ ];
    }
    // removeAttrs builder [ "memoryMax" ]
    // {
      inherit hostName;
      inherit (mesh.hosts.${hostName}) address;
      system = "x86_64-linux";
      sshUser = "nixbuild";
      sshKey = mesh.loginKeyFile;
    };
  machines = lib.mapAttrs machine mesh.builders;
  others = removeAttrs machines [ me ];
  accepts = mesh.builders ? ${me};
  memoryMax = mesh.builders.${me}.memoryMax or null;

  hook = lib.getExe (import ./build-hook.nix pkgs);
  hookConfig = pkgs.writeText "build-hook.json" (
    builtins.toJSON {
      inherit reportPort;
      # the waiting ends with the hook
      turn = lib.optionals (config.eridu.buildBudget.turn != null) [
        "${pkgs.util-linux}/bin/setpriv"
        "--pdeathsig"
        "TERM"
        (lib.getExe config.eridu.buildBudget.turn)
      ];
      inherit (config.eridu.buildBudget) first heavyBuild sizes;
      machines = lib.attrValues others;
      here =
        machines.${me} or (machine me {
          maxJobs = 1;
          speedFactor = 1;
        });
    }
  );

  # What comes in is built here or not at all: `builders` is empty for it, so it isn't sent on. Without --process-ops,
  # nix-daemon only passes the bytes on to the daemon's socket, and the option with them is lost.
  acceptBuilds = pkgs.writeShellScript "accept-builds" ''
    exec ${config.nix.package}/bin/nix-daemon \
      --extra-experimental-features "daemon-trust-override mounted-ssh-store" \
      --stdio --process-ops --force-untrusted --option builders ""
  '';
in
{
  imports = [ ./build-budget.nix ];

  options.networking.wireguardMesh = {
    builders = lib.mkOption {
      description = "The machines that take builds from the others, by their hostnames in the mesh, and how they are used.";
      type = lib.types.attrsOf lib.types.attrs;
      default = {
        mattock = {
          maxJobs = 8;
          speedFactor = 25;
          supportedFeatures = [
            "ca-derivations"
            "kvm"
            "big-parallel"
            "nixos-test"
          ];
        };
        # its 8 GB can't hold a build beside what it serves
        eridu = {
          maxJobs = 1;
          speedFactor = 4;
          preferLocalBuildOnly = true;
          memoryMax = "1G";
        };
      };
    };
  };

  config = lib.mkMerge [
    {
      nix.distributedBuilds = true;
      nix.buildMachines = map (
        machine:
        removeAttrs machine [
          "address"
          "preferLocalBuildOnly"
        ]
        // {
          protocol = "ssh-ng";
        }
      ) (lib.attrValues (lib.filterAttrs (_: machine: !machine.preferLocalBuildOnly) others));
      nix.settings.build-hook = "${hook} ${config.nix.package}/bin/nix ${hookConfig}";
      # how soon nix asks again when the hook has said to wait: most modules are built in less than a second
      nix.settings.build-poll-interval = 1;
      nix.settings.builders-use-substitutes = true;

      # what the hooks of all the machines ask before each build: the memory in KiB that builds may still use, cores, threads that run now
      systemd.sockets.machine-report = {
        wantedBy = [ "sockets.target" ];
        listenStreams = [ "${mesh.address}:${toString reportPort}" ];
        socketConfig = {
          Accept = true;
          FreeBind = true;
          TriggerLimitIntervalSec = 0;
        };
      };
      # no DynamicUser: of two that start at once, one fails, as both have the one name
      users.groups.machine-report = { };
      users.users.machine-report = {
        isSystemUser = true;
        group = "machine-report";
      };
      systemd.services."machine-report@" = {
        serviceConfig = {
          User = "machine-report";
          NoNewPrivileges = true;
          PrivateTmp = true;
          ProtectHome = true;
          ProtectSystem = "strict";
          StandardInput = "socket";
        };
        script = ''
          read -r _ _ _ threads _ < /proc/loadavg
          echo "$(${lib.getExe config.eridu.buildBudget.freeMemory}) $(nproc) ''${threads%/*}"
        '';
      };
      networking.firewall.interfaces.wg0.allowedTCPPorts = [ reportPort ];
    }
    (lib.mkIf accepts {
      nix.settings.max-jobs = mesh.builders.${me}.maxJobs;
      users.groups.nixbuild = { };
      users.users.nixbuild = {
        isSystemUser = true;
        group = "nixbuild";
        useDefaultShell = true;
        openssh.authorizedKeys.keys = lib.mapAttrsToList (
          name: key: ''restrict,from="${mesh.hosts.${name}.address}",command="${acceptBuilds}" ${key}''
        ) (removeAttrs mesh.hostKey [ me ]);
      };
    })
    # the hub's sshd has no AllowUsers: one name in it would shut everyone else out
    (lib.mkIf (accepts && me != mesh.hub) {
      services.openssh.settings.AllowUsers = [ "nixbuild" ];
    })
    # where the agents build and test (merkavah-v3/workers/src/Building.hs)
    (lib.mkIf (me != "mattock") { environment.etc."eridu/build-host".text = "mattock\n"; })
    (lib.mkIf (memoryMax != null) {
      systemd.services.nix-daemon.serviceConfig = {
        MemoryMax = memoryMax;
        MemorySwapMax = 0;
      };
    })
  ];
}
