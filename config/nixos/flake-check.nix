# flake-check.py as a program. The budget is what mattock's toplevel takes, 1186 MiB with Lanzaboote, and a little, 1000 being the aim. config-tailnet has six machines in one network, which take 1287.
{
  writeShellScriptBin,
  python3,
  nix,
}:
writeShellScriptBin "flake-check" ''
  exec ${python3}/bin/python3 -IS ${./flake-check.py} ${nix}/bin/nix 1250 '{"config-tailnet": 1350, "config-deploy-session": 2100}' "$@"
''
