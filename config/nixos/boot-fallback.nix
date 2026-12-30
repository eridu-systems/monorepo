# With systemd-boot, a generation that has never booted and fails in the initrd three times gives way to the last one that did boot.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  # every profile here is in the boot menu, beside the newest generations, and safe from garbage collection
  booted = "/nix/var/nix/profiles/system-profiles/booted";
  loader = "${config.boot.loader.efi.efiSysMountPoint}/loader";
in
{
  boot.loader.systemd-boot.bootCounting.enable = true;

  # a failed initrd reboots after a minute, in which its last lines can be read; so does any kernel panic
  boot.kernelParams = [
    "boot.panic_on_fail"
    "panic=60"
  ];

  systemd.services.remember-booted = lib.mkIf config.boot.loader.systemd-boot.enable {
    description = "keep the booted system in the boot menu";
    wantedBy = [ "multi-user.target" ];
    requires = [ "boot-complete.target" ];
    after = [ "boot-complete.target" ];
    path = [ config.nix.package ];
    serviceConfig.Type = "oneshot";
    serviceConfig.RemainAfterExit = true;
    script = ''
      mkdir -p ${dirOf booted}
      nix-env --profile ${booted} --set "$(readlink -f /run/booted-system)"
      nix-env --profile ${booted} --delete-generations old
    '';
  };

  # `preferred`, the generation just installed, is passed over once its tries are used up; `default` is then taken, and
  # NixOS would have it be the newest, booted or not
  boot.loader.systemd-boot.extraInstallCommands = ''
    system=$(${pkgs.coreutils}/bin/readlink -f /run/booted-system || true)
    entry=$(${pkgs.gnugrep}/bin/grep -lF "init=$system/init " ${loader}/entries/nixos-*.conf | ${pkgs.coreutils}/bin/head -n 1 || true)
    if [ -n "$entry" ]; then
      # systemd-boot leaves the count of tries, +LEFT-DONE, out of an entry's name
      name=$(${pkgs.coreutils}/bin/basename "$entry" .conf)
      ${pkgs.gnused}/bin/sed -i "s/^default .*/default ''${name%%+*}.conf/" ${loader}/loader.conf
    fi
  '';
}
