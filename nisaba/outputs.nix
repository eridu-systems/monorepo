# nisaba's part of the repository's flake: its dev shell and checks, and its package, which `nix/haskell-overrides.nix` puts in every Haskell package set.
{
  self,
  pkgs,
}:
let
  hp = pkgs.haskellPackages;
  hiedbShellHook = ''
    export HIEDB=$PWD/.hiedb
    [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
  '';
  devShell = hp.shellFor {
    packages = _: [ (pkgs.haskell.lib.doCheck hp.nisaba) ];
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
    name = "nisaba-cabal-test";
    buildCommand = ''
      cp -r ${self} source
      chmod -R u+w source
      cd source
      export HOME=$TMPDIR
      mkdir -p $HOME/.config/cabal
      echo 'active-repositories: :none' > $HOME/.config/cabal/config
      cabal build all --enable-tests --offline
      "$(cabal list-bin test:spec --enable-tests --offline)" --color=never
      touch $out
    '';
  });
in
{
  packages.x86_64-linux.default = hp.nisaba;
  devShells.x86_64-linux.default = devShell;
  checks.x86_64-linux.spec = cabalTest;
}
