# `sudo eridu-deploy BASE REV` puts this machine on a commit of main, and so does the unit eridu-deploy@REV, which the merge runner starts for the newest one, unless Patricia holds deploys (`holdDeploys`): what they check and do is deploy.sh. Without its gates: `nixos-rebuild switch --flake .#eridu --target-host eridu.systems --build-host eridu.systems --sudo --ask-sudo-password`.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.eridu.deploy;
  # eridu's memory holds neither the evaluation nor the builds, and ur's is the agents'
  mattock =
    if config.networking.hostName == "mattock" then
      { sshKey = ""; }
    else
      lib.findFirst (
        machine: machine.hostName == "mattock"
      ) (throw "mattock isn't one of nix.buildMachines") config.nix.buildMachines;
  run = pkgs.writeShellApplication {
    name = "eridu-deploy-run";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.gnugrep
      pkgs.gnused
      pkgs.openssh
      pkgs.util-linux
      config.nix.package
      config.systemd.package
    ];
    runtimeEnv = {
      MACHINE = config.networking.hostName;
      REPOSITORY = cfg.repository;
      HEALTHY = lib.concatStringsSep " " cfg.healthy;
      STAYING = lib.concatStringsSep " " cfg.staying;
      SETTLING = toString cfg.settling;
      FIRST = lib.optionalString (cfg.first != null) cfg.first;
      BUILDER = "deploy@mattock";
      BUILDER_KEY = mattock.sshKey;
      SESSION_USER = lib.optionalString (cfg.session != null) cfg.session.user;
      SESSION_UNITS = lib.optionalString (cfg.session != null) (
        lib.concatStringsSep " " cfg.session.units
      );
    };
    text = builtins.readFile ./deploy.sh;
  };
  mesh = config.networking.wireguardMesh;
  # deploys the commit that it or, as the forced command of `cfg.from`, ssh was given, prints how it ended, and exits as deploy.sh did
  onRequest = pkgs.writeShellApplication {
    name = "deploy-on-request";
    runtimeInputs = [
      pkgs.coreutils
      config.systemd.package
    ];
    text = ''
      rev=''${1-$SSH_ORIGINAL_COMMAND}
      [[ $rev =~ ^[0-9a-f]{40}$ ]] || { echo "not a full commit hash"; exit 2; }
      unit=eridu-deploy@$rev.service
      # the switch may restart what systemctl waits through, so the unit is asked how it ended
      systemctl start "$unit" || true
      state() { systemctl show --property=ActiveState --value "$unit"; }
      while [ "$(state)" = activating ]; do sleep 2; done
      journalctl --quiet --unit="$unit" --output=cat --lines=1 _TRANSPORT=stdout
      [ "$(state)" != inactive ] || exit 0
      status=$(systemctl show --property=ExecMainStatus --value "$unit")
      exit "$((status == 0 ? 1 : status))"
    '';
  };
  follow = pkgs.writeShellApplication {
    name = "eridu-follow";
    runtimeInputs = [ pkgs.openssh ];
    text = ''
      exec ssh -o BatchMode=yes -o IdentitiesOnly=yes -o ConnectTimeout=10 -o ServerAliveInterval=15 -i ${mattock.sshKey} deploy@${cfg.follower} "deploy-on-request $1"
    '';
  };
in
{
  options.eridu.deploy = {
    repository = lib.mkOption {
      type = lib.types.str;
      default = "https://private.git.eridu.systems/eridu";
      description = "The URL of the repository that machines are deployed from, which the builder fetches too.";
    };
    healthy = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      description = "The units that run once a deploy went well; without them the machine goes back.";
    };
    staying = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "The units that go on running after a deploy if they did before it; if one doesn't, the machine goes back.";
    };
    settling = lib.mkOption {
      type = lib.types.ints.positive;
      default = 60;
      description = "The seconds that a unit of `staying` has to go on without a new start.";
    };
    first = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "The machine that deploys a commit before this one switches to it, whose `from` this one is. If it doesn't, neither does this one.";
    };
    from = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "The machine of the mesh that may have this one deploy a commit of main, with its ssh host key.";
    };
    user = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "The user that may start eridu-deploy@REV and eridu-follow@REV, for a full commit hash REV, and nothing else of it.";
    };
    follower = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "The machine that eridu-follow@REV has deploy a commit, which nothing here waits for. Its user `deploy` has `eridu.deploy.user` and lets this one's ssh key in.";
    };
    session = lib.mkOption {
      default = null;
      description = "Whose session a deploy doesn't disturb. A commit that would, or that has other drivers than the machine booted with, is only the next boot's.";
      type = lib.types.nullOr (
        lib.types.submodule {
          options.user = lib.mkOption {
            type = lib.types.str;
            description = "The user, none of whose units may stop.";
          };
          options.units = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            description = "Patterns of the system's units that may not stop either.";
            default = [
              "display-manager.service"
              "getty@*"
              "user@*"
              "user-runtime-dir@*"
              "systemd-logind.service"
              "dbus*"
              "keyd.service"
              "bluetooth.service"
              "*.slice"
              "*.mount"
              "network*"
              "NetworkManager*"
              "wpa_supplicant*"
              "wireguard-*"
              "tailscaled.service"
              "resolvconf.service"
              "firewall.service"
            ];
          };
        }
      );
    };
  };

  config = lib.mkMerge [
    (lib.mkIf (cfg.from != null) {
      eridu.deploy.user = "deploy";
      users.groups.deploy = { };
      users.users.deploy = {
        isSystemUser = true;
        group = "deploy";
        useDefaultShell = true;
        extraGroups = [ "systemd-journal" ];
        openssh.authorizedKeys.keys = map (
          key: ''restrict,from="${mesh.hosts.${cfg.from}.address}",command="${lib.getExe onRequest}" ${key}''
        ) (lib.attrValues mesh.hostKeys.${cfg.from});
      };
    })
    {
      eridu.deploy.healthy = [ "sshd.service" ];

      environment.systemPackages = [
        onRequest
        # a unit of its own, so that a dropped connection doesn't end a deploy halfway, and there is one at a time
        (pkgs.writeShellApplication {
          name = "eridu-deploy";
          runtimeInputs = [
            pkgs.coreutils
            config.systemd.package
          ];
          text = ''
            [ $# = 2 ] || { echo "usage: sudo eridu-deploy BASE REV" >&2; exit 2; }
            started=$(date +%s)
            result=0
            systemd-run --quiet --wait --collect --unit=eridu-deploy -- ${lib.getExe run} "$2" "$1" || result=$?
            journalctl --sync
            journalctl --quiet --no-pager --output=cat --unit=eridu-deploy --since="@$started"
            exit "$result"
          '';
        })
      ];

      systemd.services."eridu-follow@" = lib.mkIf (cfg.follower != null) {
        description = "have ${cfg.follower} deploy commit %i of eridu's main";
        restartIfChanged = false;
        stopIfChanged = false;
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${lib.getExe follow} %i";
        };
      };

      systemd.services."eridu-deploy@" = {
        description = "deploy commit %i of eridu's main";
        # the switch that it makes would end it
        restartIfChanged = false;
        stopIfChanged = false;
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${lib.getExe run} %i";
        };
      };

      security.polkit = lib.mkIf (cfg.user != null) {
        enable = true;
        extraConfig = ''
          polkit.addRule(function(action, subject) {
            if (action.id == "org.freedesktop.systemd1.manage-units"
                && action.lookup("verb") == "start"
                && /^eridu-(deploy|follow)@[0-9a-f]{40}\.service$/.test(action.lookup("unit"))
                && subject.user == "${cfg.user}") {
              return polkit.Result.YES;
            }
          });
        '';
      };
    }
  ];
}
