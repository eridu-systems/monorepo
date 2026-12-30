# `format COMMIT`, for the merge runner and for `land`.
{
  writeShellApplication,
  findutils,
  git,
  haskellPackages,
  nixfmt,
}:
writeShellApplication {
  name = "format";
  runtimeInputs = [
    findutils
    git
    haskellPackages.fourmolu
    nixfmt
  ];
  text = builtins.readFile ./format.sh;
}
