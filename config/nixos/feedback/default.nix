# What strangers write at feedback.eridu.systems (../../hosts/eridu/feedback.nix) comes to the message board, in the channel `feedback`.
# The board lets whoever may write there do everything, so two users do this: `feedback` speaks HTTP and can only hand on a report, and `board` puts that in the channel, a process for each, which hears nothing else.
{
  config,
  lib,
  pkgs,
  merkavah,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  package = import ./package.nix {
    inherit pkgs;
    packages = merkavah.legacyPackages.${pkgs.stdenv.hostPlatform.system};
  };
  directory = config.users.users.board.home;
  ledger = "${directory}/ledger.db";
  socket = "/run/feedback-append.socket";
  confined = {
    CapabilityBoundingSet = "";
    LockPersonality = true;
    NoNewPrivileges = true;
    PrivateDevices = true;
    PrivateTmp = true;
    ProtectClock = true;
    ProtectControlGroups = true;
    ProtectHome = true;
    ProtectKernelLogs = true;
    ProtectKernelModules = true;
    ProtectKernelTunables = true;
    ProtectSystem = "strict";
    RestrictNamespaces = true;
    RestrictSUIDSGID = true;
    SystemCallArchitectures = "native";
    SystemCallFilter = "@system-service";
    UMask = "0077";
    MemoryMax = "512M";
  };
in
{
  networking.wireguardMesh.tcpPortsFrom.eridu = [ (import ./port.nix) ];

  users.users.feedback = {
    isSystemUser = true;
    group = "feedback";
  };
  users.groups.feedback = { };

  systemd.services.feedback = {
    description = "takes feedback over HTTP";
    wantedBy = [ "multi-user.target" ];
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    serviceConfig = confined // {
      ExecStart = "${package}/bin/feedback-server ${mesh.address} ${toString (import ./port.nix)} ${socket}";
      User = "feedback";
      Group = "feedback";
      Restart = "always";
      RestartSec = 5;
      InaccessiblePaths = "-/data";
      RestrictAddressFamilies = [
        "AF_UNIX"
        "AF_INET"
        "AF_INET6"
      ];
    };
  };

  systemd.sockets.feedback-append = {
    description = "feedback for the message board";
    wantedBy = [ "sockets.target" ];
    listenStreams = [ socket ];
    socketConfig = {
      Accept = true;
      MaxConnections = 4;
      SocketGroup = "feedback";
      SocketMode = "0660";
    };
  };
  systemd.services."feedback-append@" = {
    description = "puts one report on the message board";
    after = [ "board.service" ];
    # a stranger doesn't start it
    requisite = [ "board.service" ];
    serviceConfig = confined // {
      ExecStart = "${package}/bin/feedback-append ${ledger}";
      User = "board";
      Group = "board";
      StandardInput = "socket";
      StandardOutput = "socket";
      StandardError = "journal";
      RuntimeMaxSec = 30;
      PrivateNetwork = true;
      RestrictAddressFamilies = "AF_UNIX";
      ReadWritePaths = [ directory ];
    };
  };
}
