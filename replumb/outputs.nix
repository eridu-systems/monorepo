# replumb's part of the repository's flake: its packages, dev shell and checks.
{
  self,
  pkgs,
}:
let
  hp = pkgs.haskellPackages;
  inherit (pkgs.haskell.lib) doCheck;
  hiedbShellHook = ''
    export HIEDB=$PWD/.hiedb
    [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
  '';
  devShell = hp.shellFor {
    packages = _: [
      hp.replumb
      (doCheck hp.replumb)
      hp.replumb-wire
      hp.replumb-client
      (doCheck hp.replumb-daemon)
      (doCheck hp.replumb-session)
    ];
    nativeBuildInputs = [
      hp.cabal-install
      hp.fourmolu
      hp.hiedb
      pkgs.gitMinimal
      pkgs.nix
    ];
    shellHook = hiedbShellHook;
  };
  # The interpreter's own tests start `nix`, which a build sandbox can't, so they are only built.
  spec = devShell.overrideAttrs (_: {
    name = "replumb-spec";
    requiredSystemFeatures = [ "big-parallel" ];
    buildCommand = ''
      cp -r ${self} source
      chmod -R u+w source
      cd source
      export HOME=$TMPDIR
      mkdir -p $HOME/.config/cabal
      echo 'active-repositories: :none' > $HOME/.config/cabal/config
      cabal build all --enable-tests --offline
      for suite in replumb-daemon:test:spec replumb-session:test:session; do
        GHC_PACKAGE_PATH=$(echo $PWD/dist-newstyle/packagedb/ghc-*): "$(cabal list-bin $suite --enable-tests --offline)" --color=never
      done
      touch $out
    '';
  });
in
{
  packages.x86_64-linux = {
    default = hp.replumb;
    daemon = pkgs.callPackage ./nix/daemon.nix { } {
      haskellPackages = import ../nix/interpreter.nix pkgs;
    };
  };
  devShells.x86_64-linux.default = devShell;
  checks.x86_64-linux = { inherit spec; };
}
