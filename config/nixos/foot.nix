# foot's server (apps/terminal.nix), socket-activated like the package's own
# units, but naming the wrapped foot, which has the config. Windows are
# footclient's; they live in the server's process, so it is never restarted
# by a switch.
{ apps, ... }:
{
  environment.systemPackages = [ apps.hekhal-window ];

  systemd.user.sockets.foot-server = {
    wantedBy = [ "graphical-session.target" ];
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    unitConfig.ConditionEnvironment = "WAYLAND_DISPLAY";
    listenStreams = [ "%t/foot.sock" ];
    socketConfig.NonBlocking = true;
  };

  systemd.user.services.foot-server = {
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    unitConfig.ConditionEnvironment = "WAYLAND_DISPLAY";
    restartIfChanged = false;
    serviceConfig = {
      ExecStart = "${apps.foot}/bin/foot --server=3";
      UnsetEnvironment = [
        "LISTEN_PID"
        "LISTEN_FDS"
        "LISTEN_FDNAMES"
      ];
    };
  };
}
