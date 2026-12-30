# Android's package set, of the pin that the rest of the tree has.
{
  nixpkgs,
  # the oldest Android that the program runs on
  sdkVersion,
}:
import nixpkgs {
  localSystem = "x86_64-linux";
  crossSystem = {
    config = "aarch64-unknown-linux-android";
    rust.rustcTarget = "aarch64-linux-android";
    androidSdkVersion = sdkVersion;
    androidNdkVersion = "30";
    useAndroidPrebuilt = true;
  };
  config = {
    allowUnfree = true;
    allowUnsupportedSystem = true;
    android_sdk.accept_license = true;
  };
  overlays = [
    (import ../../nix/hackage-in-pieces.nix)
    (final: prev: {
      # NDK 30 wants the Android version in the target's name, and defines the macro of it itself
      androidndkPkgs_30 = prev.androidndkPkgs_30 // {
        clang = prev.androidndkPkgs_30.clang.overrideAttrs (old: {
          postFixup =
            old.postFixup
            + "sed -i 's/-target [^ ]*-android/&${sdkVersion}/; s/-D__ANDROID_API__=[0-9]*//g' $out/nix-support/cc-cflags\n";
        });
      };
      # static, as Android finds no library with a version in its name
      libffi =
        if prev.stdenv.hostPlatform.isAndroid then
          prev.libffi.overrideAttrs (old: {
            configureFlags = old.configureFlags ++ [
              "--disable-shared"
              "--enable-static"
            ];
            dontDisableStatic = true;
          })
        else
          prev.libffi;
      zlib =
        if prev.stdenv.hostPlatform.isAndroid then prev.zlib.override { shared = false; } else prev.zlib;
      haskell = prev.haskell // {
        # Everything is linked into the one library that Android loads, so neither shared nor profiled libraries are needed, nor GMP.
        compiler =
          prev.haskell.compiler
          // prev.lib.optionalAttrs prev.stdenv.targetPlatform.isAndroid {
            ghc9125 = prev.haskell.compiler.ghc9125.override {
              enableShared = false;
              enableProfiledLibs = false;
              enableNativeBignum = true;
              enableNuma = false;
              enableDwarf = false;
            };
          };
        packageOverrides = prev.lib.composeExtensions (prev.haskell.packageOverrides or (_: _: { })) (
          import ../../nix/haskell-overrides.nix {
            inherit (final) lib;
            pkgs = final;
            haskellLib = final.haskell.lib.compose;
          }
        );
      };
    })
  ];
}
