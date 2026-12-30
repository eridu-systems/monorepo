# Registers the paths of a VM's store. nixpkgs takes the registration's file for a name under /nix/.ro-store, but where outputs are content-addressed it is a whole path.
{ config, lib, ... }:
{
  systemd.services.register-nix-paths.script = lib.mkForce ''
    if [[ "$(cat /proc/cmdline)" =~ regInfo=([^ ]*)/registration ]]; then
      ${lib.getExe' config.nix.package.out "nix-store"} --load-db < "/nix/.ro-store/''${BASH_REMATCH[1]##*/}/registration"
    fi
  '';
}
