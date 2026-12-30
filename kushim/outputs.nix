# kushim's part of the repository's flake: its package, dev shell and checks.
{
  self,
  pkgs,
  facetious,
}:
let
  hp = pkgs.haskellPackages;
  hiedbShellHook = ''
    export HIEDB=$PWD/.hiedb
    [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
  '';
  source = pkgs.haskell.lib.appendConfigureFlag (hp.callCabal2nix "kushim" (pkgs.lib.fileset.toSource
    {
      root = ./.;
      fileset = pkgs.lib.fileset.unions [
        ./app
        ./cbits
        ./kushim.cabal
        ./src
        ./test
      ];
    }
  ) { facetious = facetious.packages.x86_64-linux.default; }) "--ghc-options=-Werror";
  kushim = pkgs.haskell.lib.dontCheck source;
  devShell = hp.shellFor {
    packages = _: [ source ];
    nativeBuildInputs = [
      hp.cabal-install
      hp.fourmolu
      hp.hiedb
      pkgs.git
      pkgs.ripgrep
    ];
    shellHook = hiedbShellHook;
  };
  cabalTest = devShell.overrideAttrs (_: {
    name = "kushim-cabal-test";
    buildCommand = ''
      cp -r ${self} source
      chmod -R u+w source
      cd source
      export HOME=$TMPDIR
      mkdir -p $HOME/.config/cabal
      echo 'active-repositories: :none' > $HOME/.config/cabal/config
      cabal build all --enable-tests --offline
      # a commit waits for the disk, and many builds may share that
      TMPDIR=/dev/shm "$(cabal list-bin test:spec --enable-tests --offline)" --color=never
      touch $out
    '';
  });
in
{
  packages.x86_64-linux.default = kushim;
  devShells.x86_64-linux.default = devShell;
  checks.x86_64-linux.spec = cabalTest;
}
