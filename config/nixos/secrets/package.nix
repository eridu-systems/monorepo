# The proxy, whose tests run when it is built.
{
  haskell,
  haskellPackages,
  lib,
}:
haskell.lib.justStaticExecutables (
  haskellPackages.callCabal2nix "eridu-secrets" (lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./eridu-secrets.cabal
      ./main.hs
      ./src
      ./test
    ];
  }) { }
)
