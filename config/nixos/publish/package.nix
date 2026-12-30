# The library of `publish`, whose tests run when it is built.
pkgs: packages:
(packages.callCabal2nix "eridu-publish" ./. { }).override (previous: {
  mkDerivation =
    arguments:
    previous.mkDerivation (
      arguments
      // {
        enableLibraryProfiling = false; # merkavah's have none
        doHaddock = false;
        testToolDepends = [
          pkgs.gitMinimal
          pkgs.gitleaks
          pkgs.gnutar
          pkgs.gzip
          pkgs.openssh
        ];
        preCheck = "export RULES=${./rules.toml} LC_ALL=C.UTF-8 SIGNER=$PWD; ssh-keygen -q -t ed25519 -N '' -f signing-key";
      }
    );
})
