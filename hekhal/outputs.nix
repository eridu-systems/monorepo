# hekhal's part of the repository's flake: its packages, checks and dev shell.
{
  self,
  pkgs,
}:
let
  haskell = pkgs.haskell.lib;
  hp = pkgs.haskellPackages;
  programs = import ./nix/programs.nix pkgs;
  tested =
    package:
    haskell.appendConfigureFlag (haskell.dontHaddock (haskell.disableLibraryProfiling (haskell.appendConfigureFlag (haskell.enableSharedExecutables package) "--ghc-options=-Werror"))) "--ghc-option=-haddock";
  withFonts =
    package:
    haskell.overrideCabal package (_: {
      preCheck = "export HEKHAL_FONTS=${fonts}";
    });
  # The package with its tests, which are in the directory.
  checked = src: package: haskell.doCheck (haskell.overrideSrc package { inherit src; });
  # It fills more memory than a small builder gives all its builds: only one with much has the feature.
  unconfigured =
    (tested (
      haskell.dontCheck (
        haskell.addTestToolDepends (haskell.addBuildTools (hp.callCabal2nix "hekhal"
          (import ../nix/source.nix pkgs.lib "hekhal" ./.)
          {
            vterm = pkgs.libvterm-neovim;
          }
        ) programs) [ pkgs.util-linux ]
      )
    )).overrideAttrs
      { requiredSystemFeatures = [ "big-parallel" ]; };
  hekhal = withFonts (
    checked (pkgs.lib.fileset.toSource {
      root = ./.;
      fileset = pkgs.lib.fileset.unions [
        ./app
        ./app-client
        ./cbits
        ./hekhal.cabal
        ./src
        ./test
      ];
    }) unconfigured
  );
  core = withFonts (checked ./core hp.hekhal-core);
  native = checked ./native (tested hp.hekhal-native);
  replumb = withFonts (checked ./replumb hp.hekhal-replumb);
  formula = checked ./formula hp.hekhal-formula;
  fontsOf = pkgs.callPackage ./nix/fonts.nix { };
  fonts = fontsOf { };
  hkOf = pkgs.callPackage ./nix/hk.nix { };
  testDesktop = import ./nix/test-desktop.nix { inherit pkgs; };
  hiedbShellHook = ''
    export HIEDB=$PWD/.hiedb
    [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
  '';
in
{
  packages.x86_64-linux = {
    default = unconfigured;
    # for who has no configuration of their own
    hk = hkOf {
      haskellPackages = hp;
      sessionPackages = import ../nix/interpreter.nix pkgs;
      main = ./nix/Main.hs;
      libraries = packages: [ packages.hekhal-replumb ];
      inherit fonts;
    };
  };
  lib = {
    hk = hkOf;
    fonts = fontsOf;
  };
  checks.x86_64-linux = {
    tests = hekhal;
    core-tests = core;
    native-tests = withFonts (haskell.addTestToolDepends native testDesktop);
    replumb-tests = replumb;
    formula-tests = formula;
  };
  devShells.x86_64-linux.default = hp.shellFor {
    packages = _: [
      hekhal
      native
      core
      hp.hekhal-core
      replumb
      hp.hekhal-replumb
      formula
      hp.hekhal-formula
    ];
    nativeBuildInputs = [
      hp.cabal-install
      hp.fourmolu
      hp.hiedb
      pkgs.tmux
      pkgs.glslang
    ]
    ++ testDesktop;
    HEKHAL_FONTS = fonts;
    shellHook = hiedbShellHook;
  };
}
