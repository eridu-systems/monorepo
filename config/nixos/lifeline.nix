# What lets someone in when memory is short, whoever used it up: what a login needs, sudoer's logins and the operator's session keep their memory.
{
  config,
  lib,
  username,
  ...
}:
let
  inherit (config.eridu) uids;
  slice =
    name: MemoryMin:
    lib.optionalAttrs (uids ? ${name}) {
      "user-${toString uids.${name}}".sliceConfig = { inherit MemoryMin; };
    };
  protected.serviceConfig.MemoryMin = "64M";
in
{
  imports = [ ./uids.nix ];

  systemd.slices = {
    # a unit is protected only as far as the slices above it are
    system.sliceConfig.MemoryMin = "1G";
    user.sliceConfig.MemoryMin = "4608M";
  }
  // slice username "4G"
  // slice "sudoer" "512M";
  systemd.units."init.scope" = {
    overrideStrategy = "asDropin";
    text = ''
      [Scope]
      MemoryMin=128M
    '';
  };
  systemd.services = {
    sshd = protected;
    systemd-logind = protected;
    systemd-journald = protected;
    ${if config.services.dbus.implementation == "broker" then "dbus-broker" else "dbus"} = protected;
  }
  // lib.optionalAttrs (uids ? ${username}) {
    # systemd's 100, and 200 for the services below it, count as a fifth of all memory each, so the kernel would kill all of the session before a program that has 8 GB. This makes it 0 for them.
    "user@${toString uids.${username}}" = {
      overrideStrategy = "asDropin";
      restartIfChanged = false;
      serviceConfig.OOMScoreAdjust = -100;
    };
  };
}
