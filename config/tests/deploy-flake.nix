# the flake that tests/deploy.nix deploys: `switch`, and `build`, which its build runs, are files that each commit writes
{
  outputs =
    { self }:
    let
      build =
        name: environment: script:
        derivation (
          environment
          // {
            inherit name;
            system = "x86_64-linux";
            builder = "/run/current-system/sw/bin/bash";
            PATH = "/run/current-system/sw/bin";
            args = [
              "-euc"
              # bash would exec a last command, and nix kills a builder that closes its output before it exits, as coreutils do
              "${script}\nexit 0"
            ];
          }
        );
    in
    {
      ours.nixosConfigurations.ur = self.ours.nixosConfigurations.eridu;
      ours.nixosConfigurations.eridu.config.system.build.toplevel =
        build "toplevel"
          {
            shared = build "shared" { } "echo shared > $out";
            switch = ''
              #!/bin/sh
              echo ${self.rev} > /etc/revision
              ${builtins.readFile ./switch}
            '';
          }
          ''
            ${builtins.readFile ./build}
            mkdir -p $out/bin
            ln -s $shared $out/shared
            printf %s "$switch" > $out/bin/switch-to-configuration
            mkdir -p $out/etc/merkavah-v3 $out/etc/systemd/system
            ln -s /etc/check-agents $out/etc/merkavah-v3/check
            touch $out/etc/systemd/system/merkavah-v3-{astra,patricia,asleep,restless}.service
            chmod +x $out/bin/switch-to-configuration
          '';
    };
}
