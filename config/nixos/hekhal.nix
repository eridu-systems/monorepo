# hekhal's servers (apps/hekhal.nix), as socket-activated user services, so
# that a window opens at once: the client connects to the socket and the
# server has the interpreter loaded already. The service's one process serves
# every window (they are threads of it), so restarting the service, or the
# socket it is part of, ends it and its windows, and no server process
# outlives it (the default KillMode, control-group, is what makes that so).
# Each build has a socket of its own, and this unit's is the one of the build
# that was current at login: the first window of a build switched to since
# starts its server itself, which retires this one.
{
  apps,
  lib,
  pkgs,
  ...
}:
let
  programs = [ "hekhal" ];
in
{
  systemd.user.sockets = lib.genAttrs programs (name: {
    wantedBy = [ "sockets.target" ];
    socketConfig.DirectoryMode = "0700";
  });

  # The name hekhal's client gives it (Hekhal.Internal.Client.socketPath), which is known once the program is built.
  systemd.packages = map (
    name:
    pkgs.runCommand "${name}-socket" { } ''
      mkdir -p $out/lib/systemd/user/${name}.socket.d
      printf '[Socket]\nListenStream=%%t/hekhal/%s.sock\n' "$(basename ${
        apps.${name}.passthru.unwrapped
      })" > $out/lib/systemd/user/${name}.socket.d/path.conf
    ''
  ) programs;

  systemd.user.services = lib.genAttrs programs (name: {
    # the terminal's own program has loaded by the time it is asked for, on a desktop: each login of an agent has a user manager too
    wantedBy = lib.optional (name == "hekhal") "graphical-session.target";
    # A user service's PATH has none of the login's: the programs a page
    # spawns by name (ssh, nix) are found on these. %u is the user's name.
    path = [
      "/run/wrappers"
      "/etc/profiles/per-user/%u"
      "/run/current-system/sw"
    ];
    unitConfig.PartOf = [ "${name}.socket" ];
    # a switch must not end the windows, one of which may be running the
    # switch
    restartIfChanged = false;
    serviceConfig.ExecStart = "${apps.${name}}/bin/${name}-server --server";
  });
}
