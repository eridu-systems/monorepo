# Programs of the Nix store as a directory that runs anywhere, with no store (./bundle.hs):
# `files` by where they go, `scripts` of /bin/sh, which find the directory as $here, `libraries` that nothing says are needed, without those that something would only open by these names if they are there, and a GHC, `ghc/bin/ghc`, that has `units` of `ghcWithPackages` and what they depend on.
{
  lib,
  runCommand,
  binutils-unwrapped,
  patchelf,
  pkgs,
  stdenv,
  writeText,
}:
{
  name,
  files,
  scripts,
  libraries,
  without,
  ghc,
  ghcWithPackages,
  units,
}:
let
  libc = "${stdenv.cc.libc}/lib";
  gcc = stdenv.cc.cc;
  target = "${stdenv.hostPlatform.config}/${gcc.version}";
  libdir = "lib/${ghc.haskellCompilerName}/lib";
  plan = writeText "plan.json" (
    builtins.toJSON {
      inherit libc units without;
      packages = "${ghcWithPackages}/${libdir}/package.conf.d";
      files =
        files
        // {
          "ghc/bin/ghc.bin" = "${ghc}/lib/${ghc.haskellCompilerName}/bin/ghc-${ghc.version}";
          "ghc/lib/ghc-usage.txt" = "${ghc}/${libdir}/ghc-usage.txt";
          # gcc's driver, an assembler and a linker, which is all of a C compiler that Haskell needs
          "linker/bin/gcc" = "${gcc}/bin/gcc";
          "linker/libexec/gcc/${target}/collect2" = "${gcc}/libexec/gcc/${target}/collect2";
          "linker/libexec/gcc/${target}/as" = "${binutils-unwrapped}/bin/as";
          "linker/libexec/gcc/${target}/ld.mold" = "${
            pkgs.callPackage ../../nix/mold-x86-64.nix { }
          }/bin/mold";
        }
        // lib.genAttrs' [ "crtbegin.o" "crtbeginS.o" "crtend.o" "crtendS.o" "libgcc.a" "libgcc_eh.a" ] (
          file: lib.nameValuePair "linker/lib/gcc/${target}/${file}" "${gcc}/lib/gcc/${target}/${file}"
        )
        // lib.genAttrs' [ "crt1.o" "Scrt1.o" "crti.o" "crtn.o" "libc_nonshared.a" ] (
          file: lib.nameValuePair "lib/${file}" "${libc}/${file}"
        );
      # those of the C library that -l names, too
      libraries =
        lib.genAttrs [
          "ld-linux-x86-64.so.2"
          "libc.so.6"
          "libm.so.6"
          "libdl.so.2"
          "libpthread.so.0"
          "librt.so.1"
        ] (file: "${libc}/${file}")
        // {
          "libgcc_s.so.1" = "${gcc.lib}/lib/libgcc_s.so.1";
          "libatomic.so.1" = "${gcc.lib}/lib/libatomic.so.1";
        }
        // libraries;
    }
  );
  # by the real path, as it may have been called by a link to it
  script =
    path: text:
    writeText (baseNameOf path) (
      "#!/bin/sh\nhere=$(readlink -f \"$0\")\n"
      + lib.concatMapStrings (_: "here=\${here%/*}\n") (lib.splitString "/" path)
      + text
    );
  allScripts = scripts // {
    "ghc/bin/ghc" = ''exec "$here/ghc/bin/ghc.bin" -B"$here/ghc/lib" "$@"'';
    # GHC's C compiler, which compiles no C
    "ghc/bin/cc" = ''
      unset LIBRARY_PATH COMPILER_PATH GCC_EXEC_PREFIX LD_RUN_PATH
      exec "$here/linker/bin/gcc" -fno-use-linker-plugin -B"$here/lib/" -L"$here/linker/scripts" -L"$here/lib" "$@" \
        -fuse-ld=mold -Xlinker -dynamic-linker -Xlinker "$here/lib/ld-linux-x86-64.so.2"
    '';
  };
in
runCommand name
  {
    nativeBuildInputs = [
      binutils-unwrapped
      patchelf
      (import ../../nix/program.nix pkgs "bundle" {
        main = ./bundle.hs;
        modules = [ ./Loading.hs ];
        libraries = p: [ p.aeson ];
      })
    ];
    passthru = { inherit plan; };
    # an interpreter that is longer than it was wouldn't survive it
    dontFixup = true;
    allowedReferences = [ ];
  }
  ''
    mkdir $out
    bundle ${plan} $out
    ${lib.concatStrings (
      lib.mapAttrsToList (path: text: "install -Dm755 ${script path text} $out/${path}\n") allScripts
    )}
    # as in GHC's, with a compiler that is found from there
    sed 's|"/nix/store/[^"]*/bin/cc"|"$topdir/../bin/cc"|g' ${ghcWithPackages}/${libdir}/settings > $out/ghc/lib/settings
    # the linker alone finds these, as GHC can't load one from a directory with a space in its name
    mkdir $out/linker/scripts
    echo 'GROUP ( libc.so.6 libc_nonshared.a AS_NEEDED ( ld-linux-x86-64.so.2 ) )' > $out/linker/scripts/libc.so
    # which gcc 16 names each time
    for name in atomic gcc_s; do echo "INPUT ( AS_NEEDED ( -l$name ) )" > $out/linker/scripts/lib''${name}_asneeded.so; done
    for name in c.so.6 m.so.6 dl.so.2 pthread.so.0 rt.so.1 gcc_s.so.1 atomic.so.1; do ln -sf lib$name $out/lib/lib''${name%%.*}.so; done
    ${ghcWithPackages}/bin/ghc-pkg --global-package-db $out/ghc/lib/package.conf.d recache
    sh ${./without-store.sh} $out
  ''
