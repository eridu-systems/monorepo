# flake-check.hs as a program. The budget is what mattock's toplevel takes, 1186 MiB with Lanzaboote, and a little, 1000 being the aim. config-tailnet has six machines in one network, which take 1287.
{
  pkgs,
  writeShellScriptBin,
  nix,
}:
writeShellScriptBin "flake-check" ''
  exec ${
    pkgs.lib.getExe (
      import ../../nix/program.nix pkgs "flake-check" {
        main = ./flake-check.hs;
        libraries = p: [
          p.aeson
          p.async
        ];
      }
    )
  } ${nix}/bin/nix 1250 '{"config-tailnet": 1350, "config-deploy-session": 2100}' "$@"
''
