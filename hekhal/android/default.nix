# hekhal as an app for Android: `nix-build -A apk`.
{
  nixpkgs ?
    let
      inherit (builtins.fromJSON (builtins.readFile ../../flake.lock)) nodes;
    in
    builtins.fetchTree nodes.${nodes.root.inputs.nixpkgs}.locked,
}:
let
  sdkVersion = "30";
  host = import nixpkgs {
    system = "x86_64-linux";
    config = {
      allowUnfree = true;
      android_sdk.accept_license = true;
    };
  };
  pkgs = import ./pkgs.nix { inherit nixpkgs sdkVersion; };
  libraries = import ./libraries.nix {
    inherit (host) sdl3 freetype harfbuzz;
    inherit (pkgs) buildPackages;
    inherit sdkVersion;
  };
  haskellLib = pkgs.haskell.lib.compose;
  haskellPackages = pkgs.haskellPackages.extend (
    self: super: {
      # nothing here has Template Haskell to run, which would take GHC's interpreter in a program of Android's: iserv-proxy names functions that NDK 30 no longer has
      mkDerivation =
        arguments:
        super.mkDerivation (
          arguments
          // {
            enableExternalInterpreter = false;
            enableLibraryProfiling = false;
            # as parts of a library
            configureFlags = arguments.configureFlags or [ ] ++ [
              "--ghc-option=-fPIC"
              "--ghc-option=-fexternal-dynamic-refs"
            ];
          }
        );
      # it reads its files where the environment says instead of having them all in it, which takes Template Haskell
      hyphenation = haskellLib.disableCabalFlag "embed" super.hyphenation;
      hekhal-core = super.hekhal-core.override { inherit (libraries) harfbuzz; };
      hekhal-formula = super.hekhal-formula.override { ratex_ffi = host.callPackage ./ratex.nix { }; };
      # it has only Intel's instructions, and knows no other machine
      blake3 = haskellLib.appendConfigureFlags [
        "-f-avx512"
        "-f-avx2"
        "-f-sse41"
        "-f-sse2"
        "--ghc-option=-optc-DBLAKE3_USE_NEON=0"
      ] super.blake3;
      # Android's libc has the threads
      direct-sqlite = haskellLib.overrideCabal {
        postPatch = "sed -i '/extra-libraries: *pthread/d' direct-sqlite.cabal";
      } super.direct-sqlite;
      hekhal-native =
        haskellLib.overrideCabal
          { preBuild = "${host.glslang}/bin/glslang -V --quiet -o cbits/drop.spv shaders/drop.frag"; }
          (
            haskellLib.dontHaddock (
              haskellLib.dontCheck (
                self.callCabal2nixWithOptions "hekhal-native" ../native "--flag=android" {
                  inherit (libraries) sdl3 freetype;
                }
              )
            )
          );
    }
  );
  fonts = host.callPackage ../nix/fonts.nix { } { };
in
rec {
  inherit pkgs libraries haskellPackages;

  main = pkgs.stdenv.mkDerivation {
    name = "hekhal-android-main";
    nativeBuildInputs = [
      (haskellPackages.ghcWithPackages (packages: [
        packages.hekhal-native
        packages.hekhal-replumb
      ]))
    ];
    dontUnpack = true;
    # only what the activity looks for is exported, so that the linker can leave out what nothing uses
    buildPhase = ''
      echo '{ global: SDL_main; local: *; };' > exports
      mkdir -p $out/lib objects
      ${pkgs.stdenv.cc.targetPrefix}ghc -O1 -fPIC -fexternal-dynamic-refs -XGHC2024 -XBlockArguments -XDeriveAnyClass -XOverloadedRecordDot -XOverloadedStrings -Wall -Werror -threaded -no-hs-main -shared -flink-rts -outputdir objects \
        -I${libraries.sdl3}/include ${./main.c} ${./Main.hs} -llog -o $out/lib/libmain.so \
        -optl-Wl,-soname,libmain.so -optl-Wl,--version-script,exports -optl-Wl,--gc-sections -optl-Wl,-Bsymbolic -optl-Wl,--wrap=SDL_RenderPresent
      cp $out/lib/libmain.so $out/unstripped.so
      $STRIP --strip-unneeded $out/lib/libmain.so
    '';
    dontInstall = true;
    dontFixup = true;
  };

  apk = host.callPackage ./apk.nix { } {
    inherit main;
    inherit (libraries) sdl3;
    assets = host.runCommand "hekhal-android-assets" { } ''
      mkdir -p $out/fonts $out/hyphenation
      cp -L ${fonts}/* $out/fonts
      tar xf ${haskellPackages.hyphenation.src} --strip-components 2 -C $out/hyphenation --wildcards '*/data/hyph-en-us.*'
      cd $out
      ls -d */* > files
    '';
    inherit sdkVersion;
  };
}
