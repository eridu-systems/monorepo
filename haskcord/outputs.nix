# haskcord's part of the repository's flake: its package, dev shell and checks.
{
  self,
  pkgs,
}:
let
  hp = pkgs.haskellPackages;
  source = hp.callCabal2nix "haskcord" (pkgs.lib.fileset.toSource {
    root = ./.;
    fileset = pkgs.lib.fileset.unions [
      ./haskcord.cabal
      ./src
      ./test
    ];
  }) { };
  devShell = hp.shellFor {
    packages = _: [ source ];
    nativeBuildInputs = [
      hp.cabal-install
      hp.fourmolu
      hp.hiedb
      pkgs.git
      pkgs.ripgrep
    ];
    shellHook = ''
      export HIEDB=$PWD/.hiedb
      [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
    '';
  };
  cabalTest = devShell.overrideAttrs (_: {
    name = "haskcord-cabal-test";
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
  packages.x86_64-linux.default = hp.haskcord;
  devShells.x86_64-linux.default = devShell;
  checks.x86_64-linux.spec = cabalTest;
}
