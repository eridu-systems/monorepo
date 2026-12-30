# A shell to work on the packages in: `compile` has GHC alone check all their modules at once, without Nix, and keeps what it knows of them for hiedb.
pkgs:
{
  packages,
  tools ? [ ],
  environment ? { },
}:
let
  inherit (pkgs) lib;
  dialect = import ../nix/dialect.nix;
  names = map (package: package.pname) packages;
  sources = package: "${lib.removePrefix "${toString ../.}/" (toString package.root)}";
  compile = pkgs.writeShellScriptBin "compile" ''
    set -e
    cd "$(git rev-parse --show-toplevel)"
    ${lib.concatMapStrings (package: ''
      ghc --make -j -no-link -dynamic -outputdir .compiled/${package.pname} -fwrite-ide-info -hiedir .hie \
        -fno-diagnostics-show-caret -fprint-error-index-links=never -fkeep-going \
        -X${dialect.language} ${
          toString (map (extension: "-X${extension}") (dialect.extensions ++ package.extensions))
        } ${toString dialect.ghcOptions} \
        ${toString (map (other: "-i${sources other}/src") packages)} -i${sources package}/test \
        $(find ${sources package}/src ${
          lib.optionalString (package.tests != { }) "${sources package}/test"
        } -name '*.hs' ! -name Main.hs) "$@"
    '') packages}
    hiedb index .hie > /dev/null
  '';
in
pkgs.mkShell (
  {
    packages = [
      (pkgs.haskellPackages.ghcWithPackages (
        set:
        map (name: set.${name}) (
          lib.subtractLists names (lib.unique (lib.concatMap (package: package.needs) packages))
        )
      ))
      pkgs.haskellPackages.fourmolu
      pkgs.haskellPackages.hiedb
      pkgs.git
      pkgs.ripgrep
      compile
    ]
    ++ tools;
    shellHook = "export HIEDB=$(git rev-parse --show-toplevel)/.hiedb";
  }
  // environment
)
