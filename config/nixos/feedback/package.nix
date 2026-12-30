# The programs of ./default.nix, whose tests run when they are built, from a set that has merkavah's packages.
{ pkgs, packages }:
pkgs.haskell.lib.justStaticExecutables (
  (packages.callCabal2nix "eridu-feedback" ./. { }).override (previous: {
    mkDerivation =
      arguments:
      previous.mkDerivation (
        arguments
        // {
          enableLibraryProfiling = false; # merkavah's have none
          doHaddock = false;
          doCheck = true;
          preCheck = "export LC_ALL=C.UTF-8";
        }
      );
  })
)
