# What the flake has of a project whose packages, `names`, need nothing said of them here: the first as a package, the tests of all, and a shell.
pkgs: names:
let
  inherit (pkgs) lib;
  inherit (pkgs.haskellPackages) unoptimised;
  of' = lib.getAttrs names unoptimised;
in
{
  packages.x86_64-linux.default = pkgs.haskellPackages.${lib.head names};
  # The scripts of the tests, by name.
  tests.x86_64-linux = lib.concatMapAttrs (_: package: package.tests) of';
  checks.x86_64-linux = lib.mapAttrs' (
    name: package: lib.nameValuePair "${name}-spec" package.tested
  ) (lib.filterAttrs (_: package: package.tests != { }) of');
  # Each runs in the full run of what is live.
  slowChecks.x86_64-linux = lib.concatMapAttrs (
    name: package:
    lib.optionalAttrs (package.slow != [ ]) { "${name}-slow-spec" = package.testedSlowly; }
  ) of';
  devShells.x86_64-linux.default = import ./shell.nix pkgs { packages = lib.attrValues of'; };
}
