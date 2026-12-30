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
  # It fills more memory than a small builder gives all its builds: only one with much has the feature.
  hekhal =
    (withFonts (
      tested (
        haskell.addTestToolDepends (haskell.addBuildTools (hp.callCabal2nix "hekhal" ./. {
          vterm = pkgs.libvterm-neovim;
        }) programs) [ pkgs.util-linux ]
      )
    )).overrideAttrs
      { requiredSystemFeatures = [ "big-parallel" ]; };
  unconfigured = haskell.dontCheck hekhal;
  core = withFonts (haskell.doCheck hp.hekhal-core);
  native = tested hp.hekhal-native;
  replumb = withFonts (haskell.doCheck hp.hekhal-replumb);
  formula = haskell.doCheck hp.hekhal-formula;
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
    native-tests = withFonts (haskell.addTestToolDepends (haskell.doCheck native) testDesktop);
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
