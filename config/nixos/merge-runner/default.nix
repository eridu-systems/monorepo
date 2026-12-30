# The merge runner: puts main's newest commit on eridu and ur, ten minutes apart at least (../deploy), has mattock follow, has CI test what is live (../ci), and tells what came of it (src/MergeRunner.hs). Patricia holds and allows deploys (src/Deploys.hs).
{
  config,
  lib,
  pkgs,
  merkavah,
  private,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  name = "merge-runner";
  home = "/data/${name}";
  known = import ../merkavah-v3/known.nix {
    inherit
      lib
      pkgs
      mesh
      private
      ;
  };
  format = pkgs.callPackage ./format.nix { };
in
{
  imports = [ ../merkavah-v3/workers/checks.nix ];

  eridu.deploy.user = name;
  # without it nothing would bring the commit that mends it
  eridu.deploy.healthy = [ "${name}.service" ];
  eridu.deploy.staying = [ "${name}.service" ];
  services.ledgerCopies.${name} = "${home}/ledger.db";

  users.users.${name} = {
    isSystemUser = true;
    group = name;
    inherit home;
    # the key to the repositories on eridu, and why a deploy failed
    extraGroups = [
      "mrkvh-gateway"
      "systemd-journal"
    ];
  };
  users.groups.${name} = { };
  systemd.tmpfiles.rules = [
    "d ${home} 0700 ${name} ${name} -"
    # its identity, which is made by hand
    "Z ${home} - ${name} ${name} -"
  ];

  systemd.services.${name} = {
    description = "the merge runner, which deploys main";
    wantedBy = [ "multi-user.target" ];
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    unitConfig.RequiresMountsFor = home;
    path = [
      config.programs.ssh.package
      config.systemd.package
      format
      pkgs.curl
      pkgs.git
    ];
    environment = {
      ADDRESS = "${mesh.address}:7284";
      MERKAVAH_LEDGER = "${home}/ledger.db";
      GIT_AUTHOR_NAME = name;
      GIT_AUTHOR_EMAIL = "${name}@eridu.systems";
      GIT_COMMITTER_NAME = name;
      GIT_COMMITTER_EMAIL = "${name}@eridu.systems";
      LANG = "C.UTF-8";
    };
    preStart = ''
      mkdir -p ~/.local/share/facetious
      ln -sfn ${known} ~/.local/share/facetious/known
    '';
    serviceConfig = {
      ExecStart = lib.getExe (
        merkavah.lib.agent {
          inherit name;
          main = ./main.hs;
          libraries = import ../merkavah-v3/workers/library.nix;
        }
      );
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
}
