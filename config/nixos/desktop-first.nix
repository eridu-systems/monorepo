# The operator's desktop has the graphics card first: what other users compute on it stops while she scrolls, plays or watches something (desktop-first.hs).
{
  lib,
  pkgs,
  username,
  ...
}:
{
  systemd.services.desktop-first = {
    description = "stop the others' work on the graphics card while the desktop draws";
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      ExecStart = "${
        lib.getExe (import ../../nix/program.nix pkgs "desktop-first" { main = ./desktop-first.hs; })
      } ${username} niri";
      Restart = "always";
      CapabilityBoundingSet = [
        "CAP_KILL"
        "CAP_SYS_PTRACE"
        "CAP_DAC_READ_SEARCH"
      ];
      NoNewPrivileges = true;
      PrivateNetwork = true;
      ProtectSystem = "strict";
      ProtectHome = true;
      MemoryMax = "200M";
    };
  };
}
