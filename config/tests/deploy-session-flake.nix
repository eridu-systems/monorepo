# the flake that tests/deploy-session.nix deploys: mattock's toplevel is one of the specialisations that it booted with, which the file `system` of each commit names, with another kernel if `kernel` isn't empty
{
  outputs =
    { self }:
    let
      build =
        name: script:
        derivation {
          inherit name;
          system = "x86_64-linux";
          builder = "/run/current-system/sw/bin/bash";
          PATH = "/run/current-system/sw/bin";
          args = [
            "-euc"
            "${script}\nexit 0"
          ];
        };
    in
    {
      ours.nixosConfigurations.mattock.config.system.build.toplevel = build "toplevel" ''
        system=$(readlink -f "/run/booted-system/specialisation/$(cat ${./system})")
        mkdir -p $out/bin
        ln -s "$system"/* $out/ 2>/dev/null || true
        ln -s "$system/bin/.switch-to-configuration-wrapped" $out/bin/
        printf '#!/bin/sh\ncase $1 in switch) echo ${self.rev} > /etc/revision ;; esac\nexec %s "$@"\n' "$system/bin/switch-to-configuration" > $out/bin/switch-to-configuration
        chmod +x $out/bin/switch-to-configuration
        if [ -s ${./kernel} ]; then rm $out/kernel; echo other > $out/kernel; fi
      '';
    };
}
