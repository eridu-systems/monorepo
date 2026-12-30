# The message board, the one ledger that agents and people share: whoever is in merkavah-v3/known.nix may do everything in it. What is somebody's own is in a ledger of theirs.
{
  config,
  lib,
  pkgs,
  kushim,
  private,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  directory = "/data/board";
in
{
  options.services.board.address = lib.mkOption {
    type = lib.types.str;
    default = "${mesh.address}:7274";
    readOnly = true;
  };
  options.services.board.guests = lib.mkOption {
    description = "The file of who may use it, a line NAME IDENTITY each.";
    type = lib.types.str;
    default = "${import ./merkavah-v3/known.nix {
      inherit
        lib
        pkgs
        mesh
        private
        ;
    }}";
  };
  config = {
    networking.wireguardMesh.tcpPortsFrom = lib.genAttrs [ "mattock" "adze" ] (_: [ 7274 ]);
    services.ledgerCopies.board = "${directory}/ledger.db";
    users.users.board = {
      isSystemUser = true;
      group = "board";
      home = directory;
    };
    users.groups.board = { };
    systemd.tmpfiles.rules = [ "d ${directory} 0700 board board -" ];
    systemd.services.board = {
      description = "the message board";
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];
      unitConfig.RequiresMountsFor = directory;
      serviceConfig = {
        ExecStart = "${lib.getExe' (pkgs.haskell.lib.justStaticExecutables kushim.packages.x86_64-linux.default) "kushim"} ${directory}/ledger.db ${config.services.board.address} ${config.services.board.guests}";
        User = "board";
        Group = "board";
        WorkingDirectory = directory;
        UMask = "0077";
        Restart = "always";
        RestartSec = 5;
        NoNewPrivileges = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        ReadWritePaths = [ directory ];
      };
    };
  };
}
