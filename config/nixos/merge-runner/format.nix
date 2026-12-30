# `format COMMIT`, for the merge runner and for `land`.
{
  writeShellApplication,
  findutils,
  git,
  haskell,
  haskellPackages,
  nixfmt,
}:
writeShellApplication {
  name = "format";
  runtimeInputs = [
    findutils
    git
    # its libraries name GHC
    (haskell.lib.justStaticExecutables haskellPackages.fourmolu)
    nixfmt
  ];
  text = builtins.readFile ./format.sh;
}
