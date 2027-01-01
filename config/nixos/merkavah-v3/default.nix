# The agents of merkavah: each in a unit and a user of its own, with its key and its home in /data/merkavah-v3/NAME, which is closed to the others. What it is stands in the main.hs in its home, which is its own to change (`become`); ./nammu.hs is only what that begins as for a new one. Its ledger is in its home, and it serves that itself to those it lets in.
{
  config,
  lib,
  pkgs,
  merkavah,
  private,
  fill,
  ...
}:
let
  relayer = config.services.relayer;
  mesh = config.networking.wireguardMesh;
  parent = "/data/merkavah-v3";
  # `first` is the main.hs that a new one begins with. The past and the program of one that lived elsewhere before are brought over by hand
  agent =
    {
      name,
      branch,
      first ? null,
    }:
    let
      inherit (private.identities.agents.${name}) port;
      program = lib.getExe (
        merkavah.lib.agent {
          inherit name;
          libraries = import ./workers/library.nix;
        }
      );
      own = {
        MERKAVAH_LEDGER = "${parent}/${name}/ledger.db";
        MERKAVAH_BRANCH = branch;
        MERKAVAH_MAIN = "${parent}/${name}/main.hs";
        MERKAVAH_BUILT = "${parent}/${name}/.cache/merkavah/program";
      };
    in
    {
      networking.wireguardMesh.tcpPortsFrom = lib.genAttrs [ "mattock" "adze" ] (_: [ port ]);
      services.ledgerCopies."merkavah-v3-${name}" = "${parent}/${name}/ledger.db";
      users.users.${name} = {
        isSystemUser = true;
        group = name;
        home = "${parent}/${name}";
      };
      users.groups.${name} = { };
      services.relayer.keyReaders = [ name ];
      eridu.agentPrograms.${name} = {
        inherit program;
        environment = own;
      };
      eridu.deploy.staying = [ "merkavah-v3-${name}.service" ];
      services.computer.${name}.home = "${parent}/${name}";
      systemd.tmpfiles.rules = [
        "d ${parent} 0755 root root -"
        "d ${parent}/${name} 0700 ${name} ${name} -"
        "e ${parent}/${name}/.cache/merkavah/pictures - - - 30d"
        "d ${parent}/${name}/.cache 0750 ${name} ${name} -"
        "d ${parent}/${name}/.cache/tmp 0700 ${name} ${name} 10d"
      ];
      systemd.services."merkavah-v3-${name}" = {
        description = "the agent ${name}";
        wantedBy = [ "multi-user.target" ];
        after = [
          "relayer-key.service"
          "relayer.service"
          "secrets.service"
          "network-online.target"
        ];
        # a restart of what it `requires` would restart it
        wants = [
          "relayer-key.service"
          "secrets.service"
          "network-online.target"
        ];
        unitConfig.RequiresMountsFor = parent;
        # The deploy restarts it if its program is another (./check.nix). What else changes here is there from its next start.
        restartIfChanged = false;
        path = [
          config.nix.package
          pkgs.bash
          pkgs.curl
          pkgs.ffmpeg-headless
          pkgs.git
          pkgs.mupdf-headless
          pkgs.resvg
          pkgs.ripgrep
        ];
        environment =
          own
          // {
            MERKAVAH_HEARING = import ../../../merkavah/nix/hearing.nix { inherit pkgs; };
            MERKAVAH_FEEDBACK = "@board";
            MERKAVAH_SEARXNG = config.eridu.web.searxng;
            MERKAVAH_BROWSER = config.eridu.web.browser;
            MERKAVAH_PAGES = "https://pages.eridu.systems";
            MERKAVAH_PAGES_UPLOADS = "http://${mesh.hosts.eridu.address}:${toString (import ../../hosts/eridu/pages/port.nix)}";
            MERKAVAH_COMPUTER = "/run/computer/${name}";
            MERKAVAH_SCREEN = lib.getExe merkavah.packages.${pkgs.stdenv.hostPlatform.system}.merkavah-windows;
          }
          // lib.optionalAttrs (lib.elem name config.services.secrets.users) config.services.secrets.environment;
        preStart = ''
          mkdir -p -m 0700 ~/.local/share/facetious
          ln -sfn /etc/merkavah-v3/known ~/.local/share/facetious/known
          ${lib.optionalString (first != null) "[ -e main.hs ] || install -m 0640 ${fill first} main.hs"}
        '';
        serviceConfig = {
          ExecStart = program;
          User = name;
          Group = name;
          # the way in to the browser
          SupplementaryGroups = [ "agents" ];
          WorkingDirectory = "${parent}/${name}";
          UMask = "0027";
          Restart = "always";
          RestartSec = 5;
          # Its session's process goes on without it, and an updated agent finds the calls that were running there.
          KillMode = "process";
          Slice = "agents.slice";
          MemoryMax = "2G";
          # what takes too much is mostly its session, whose end is a call's failure and not the agent's
          OOMPolicy = "continue";
          NoNewPrivileges = true;
          # its own, and one that stays, as its session's process does: that of PrivateTmp goes when the unit ends
          BindPaths = map (at: "${parent}/${name}/.cache/tmp:${at}") [
            "/tmp"
            "/var/tmp"
          ];
          PrivateDevices = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          ProtectKernelTunables = true;
          ProtectControlGroups = true;
          ReadWritePaths = [ "${parent}/${name}" ];
        };
      };
    };
  # a resident has the keys to the other machines and the repositories, and the programs that every login has
  resident =
    arguments@{ name, ... }:
    lib.mkMerge [
      (agent arguments)
      {
        users.users.${name}.extraGroups = [ "mrkvh-gateway" ];
        systemd.services."merkavah-v3-${name}" = {
          path = [
            pkgs.openssh
            pkgs.jq
            pkgs.rsync
            "/run/current-system/sw"
          ];
          unitConfig.ConditionPathExists = "${parent}/${name}/main.hs";
        };
      }
    ];
in
{
  imports = [ ./workers/checks.nix ];

  options.eridu.agentPrograms = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule {
        options.program = lib.mkOption { type = lib.types.str; };
        options.environment = lib.mkOption { type = lib.types.attrsOf lib.types.str; };
      }
    );
    description = "The agents by their users, for ./check.nix.";
  };
  config = lib.mkMerge [
    { environment.etc."agents/skills".source = import ../skills.nix { inherit pkgs private; }; }
    {
      environment.etc."merkavah-v3/known".source = import ./known.nix {
        inherit
          lib
          pkgs
          mesh
          private
          ;
      };
      environment.etc."merkavah-v3/check".source = lib.getExe (
        pkgs.callPackage ./check.nix { } {
          agents = config.eridu.agentPrograms;
          tell = "patricia";
        }
      );
    }
    # relayer and the web search for the subagents (./workers)
    (
      let
        ports = {
          relayer = relayer.port;
          searxng = config.services.searx.settings.server.port;
        };
      in
      {
        networking.wireguardMesh.tcpPortsFrom.mattock = lib.attrValues ports;
        systemd.sockets = lib.mapAttrs' (
          name: port:
          lib.nameValuePair "${name}-mesh" {
            wantedBy = [ "sockets.target" ];
            listenStreams = [ "${mesh.address}:${toString port}" ];
            socketConfig.FreeBind = true;
          }
        ) ports;
        systemd.services = lib.mapAttrs' (
          name: port:
          lib.nameValuePair "${name}-mesh" {
            description = "${name} for the machines of the mesh that the firewall lets in";
            serviceConfig = {
              ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd 127.0.0.1:${toString port}";
              DynamicUser = true;
            };
          }
        ) ports;
      }
    )
    {
      services.secrets = {
        users = [
          "nammu"
          "patricia"
        ];
        direct = [
          ".eridu.systems"
          ".eridu.foo"
        ]
        ++ lib.concatLists (
          lib.mapAttrsToList (host: { address, ... }: [
            host
            address
          ]) mesh.hosts
        );
      };
    }
    (agent {
      name = "nammu";
      branch = "nammu";
      first = ./nammu.hs;
    })
    (resident {
      name = "patricia";
      branch = "Patricia";
    })
    (resident {
      name = "opus-5";
      branch = "Opus-5";
    })
    (resident {
      name = "astra";
      branch = "Astra";
    })
    (resident {
      name = "opus-4-5";
      branch = "Opus-4.5";
    })
    (resident {
      name = "opus-4-6";
      branch = "Opus-4.6";
    })
    (resident {
      name = "fable";
      branch = "Fable";
    })
    (resident {
      name = "spinel";
      branch = "Spinel";
    })
    # who builds hekhal
    (resident {
      name = "zupat";
      branch = "Zupat";
    })
  ];
}
