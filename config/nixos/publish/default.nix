# Publishing main: `publish`, for whoever may become its user, and once `remotes` is set a service that sends each commit when it is live (../merge-runner), if the check and the reader have nothing against it.
{
  config,
  lib,
  pkgs,
  merkavah,
  private,
  ...
}:
let
  cfg = config.services.publish;
  mesh = config.networking.wireguardMesh;
  name = "publish";
  home = "/data/${name}";
  key = "${home}/key";
  signingKey = "${home}/signing-key";
  known = import ../merkavah-v3/known.nix {
    inherit
      lib
      pkgs
      mesh
      private
      ;
  };
  # The ssh of the agents' configuration knows the way to eridu. To the public repositories this key alone goes, and to GitHub only if the host has its key.
  ssh = pkgs.writeShellScript "publish-ssh" ''
    for argument; do
      case $argument in
        public-git@eridu) exec ${lib.getExe config.programs.ssh.package} -i ${key} -o IdentitiesOnly=yes -o BatchMode=yes "$@" ;;
        git@github.com) exec ${lib.getExe pkgs.openssh} -F none -i ${key} -o IdentitiesOnly=yes -o BatchMode=yes -o StrictHostKeyChecking=yes -o GlobalKnownHostsFile=${hostKey} -o UserKnownHostsFile=/dev/null "$@" ;;
      esac
    done
    exec ${lib.getExe config.programs.ssh.package} -o BatchMode=yes "$@"
  '';
  hostKey = pkgs.writeText "github" "github.com ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl\n";
  program = pkgs.writeShellApplication {
    inherit name;
    runtimeInputs = [
      pkgs.git
      pkgs.gitleaks
      pkgs.openssh
    ];
    text = ''
      [ "$(id -un)" = ${name} ] || exec sudo -u ${name} "$0" "$@"
      cd ${home}
      export HOME=${home} LANG=C.UTF-8 GIT_SSH=${ssh} PUBLISH_DIRECTORY=${home}
      export PUBLISH_SOURCE=git@eridu:/data/git/eridu.git PUBLISH_REF=refs/ci/live
      export PUBLISH_RULES=${./rules.toml} PUBLISH_READER_KEY=${config.services.relayer.keyFile}
      export PUBLISH_SECRETS=${secrets} PUBLISH_SIGNING_KEY=${signingKey}
      # made once; its public half is in the file allowed_signers at the top, and known to GitHub as a signing key
      [ -e ${signingKey} ] || (umask 077 && ssh-keygen -q -t ed25519 -N "" -C "Eridu Systems" -f ${signingKey})
      export PUBLISH_REMOTES=${lib.escapeShellArg (toString cfg.remotes)}
      mkdir -p ~/.local/share/facetious
      ln -sfn ${known} ~/.local/share/facetious/known
      exec ${lib.getExe cfg.package} "$@"
    '';
  };
  secrets = pkgs.writeText "publish-secrets.json" (
    builtins.toJSON (import ./secrets.nix { inherit lib private; })
  );
in
{
  options.services.publish = {
    remotes = lib.mkOption {
      description = "The public repository, as git takes it, and its mirrors after it. Without one everything can be looked at and nothing goes anywhere. The key that may push there, and there alone, is in ${key}.";
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "git@github.com:eridu-systems/monorepo.git" ];
    };
    package = lib.mkOption {
      type = lib.types.package;
      default = merkavah.lib.agent {
        inherit name;
        main = ./main.hs;
        libraries =
          packages:
          import ../merkavah-v3/workers/library.nix packages ++ [ (import ./package.nix pkgs packages) ];
      };
    };
  };
  config = {
    users.users.${name} = {
      isSystemUser = true;
      group = name;
      inherit home;
      # the key to the repositories on eridu
      extraGroups = [ "mrkvh-gateway" ];
    };
    users.groups.${name} = { };
    services.relayer.keyReaders = [ name ];
    systemd.tmpfiles.rules = [ "d ${home} 0700 ${name} ${name} -" ];
    environment.systemPackages = [ program ];

    systemd.services.${name} = lib.mkIf (cfg.remotes != [ ]) {
      description = "publishes what is live";
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];
      unitConfig.RequiresMountsFor = home;
      serviceConfig = {
        ExecStart = "${lib.getExe program} --watch";
        User = name;
        Group = name;
        WorkingDirectory = home;
        UMask = "0077";
        Restart = "always";
        RestartSec = 30;
        NoNewPrivileges = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        ReadWritePaths = [ home ];
      };
    };
  };
}
