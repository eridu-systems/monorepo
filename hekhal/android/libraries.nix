# The C libraries under a window, for Android, by the build of the NDK's own that each of them supports. The letters' are static; SDL is a library of its own, as its Java loads it.
{
  buildPackages,
  sdkVersion,
  sdl3,
  freetype,
  harfbuzz,
}:
let
  ndk = "${
    (buildPackages.androidenv.composeAndroidPackages {
      includeNDK = true;
      ndkVersion = "30.0.16248370";
    }).ndk-bundle
  }/libexec/android-sdk/ndk-bundle";
  library =
    {
      source,
      flags,
      postPatch ? "",
    }:
    buildPackages.stdenvNoCC.mkDerivation {
      inherit (source) version src;
      inherit postPatch;
      pname = "${source.pname}-android";
      nativeBuildInputs = [
        buildPackages.cmake
        buildPackages.ninja
      ];
      # by its own flags alone, as nixpkgs' would name a compiler
      configurePhase = "cmake -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX=$out -B build $cmakeFlags && cd build";
      cmakeFlags = [
        "-DCMAKE_TOOLCHAIN_FILE=${ndk}/build/cmake/android.toolchain.cmake"
        "-DANDROID_ABI=arm64-v8a"
        "-DANDROID_PLATFORM=android-${sdkVersion}"
        "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
      ]
      ++ flags;
      postInstall = "find $out/lib -name '*.so' -exec ${ndk}/toolchains/llvm/prebuilt/linux-x86_64/bin/llvm-strip --strip-unneeded {} +";
      dontFixup = true;
    };
in
{
  sdl3 = library {
    source = sdl3;
    # each wait for an event woke itself, for ever: as SDL's main branch has it
    postPatch = ''
      substituteInPlace src/events/SDL_events.c --replace-fail \
        "if (used > 0 && action == SDL_ADDEVENT) {" "if (used > 0 && action == SDL_ADDEVENT && events->type != SDL_EVENT_POLL_SENTINEL) {"
    '';
    flags = [
      "-DSDL_SHARED=ON"
      "-DSDL_STATIC=OFF"
      "-DSDL_TEST_LIBRARY=OFF"
    ];
  };
  freetype = library {
    source = freetype;
    flags = [
      "-DBUILD_SHARED_LIBS=OFF"
      "-DFT_DISABLE_ZLIB=ON"
      "-DFT_DISABLE_BZIP2=ON"
      "-DFT_DISABLE_PNG=ON"
      "-DFT_DISABLE_HARFBUZZ=ON"
      "-DFT_DISABLE_BROTLI=ON"
    ];
  };
  harfbuzz = library {
    source = harfbuzz;
    flags = [
      "-DBUILD_SHARED_LIBS=OFF"
      "-DHB_BUILD_SUBSET=OFF"
    ];
  };
}
