# Collects garbage until `until` GiB are free whenever less than `below` are. With nix's own min-free, every nix command that writes to
# the store waits for a collection of its own, one after the other, for as long as there is too little garbage.
{ below, until }:
{ config, ... }:
{
  systemd.services.nix-gc-when-low = {
    description = "collect Nix garbage if the disk is nearly full";
    startAt = "*:0/10";
    path = [ config.nix.package ];
    serviceConfig.Type = "oneshot";
    script = ''
      # rounded up
      free=$(df --output=avail --block-size=1G /nix/store | tail -n 1)
      [ "$free" -gt ${toString below} ] || nix-store --quiet --gc --max-freed $(((${toString until} - free) * 1024 ** 3))
    '';
  };
}
