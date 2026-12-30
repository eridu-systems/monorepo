# The package set of the sessions of agents and of hk. An interpreter loads only dynamic libraries and reads documentation from their interface files,
# so its GHC and the packages it loads skip profiling, static libraries and their interface files, and HTML docs.
pkgs:
let
  lib = pkgs.lib;
  linker = pkgs.callPackage ./linker.nix { };
  # Its settings name the C compiler without a path, so that gcc is not in the closure: a build finds stdenv's, and `ghcWithPackages` has `linker`.
  ghc =
    (pkgs.haskellPackages.ghc.override {
      enableProfiledLibs = false;
      enableDocs = false;
      # Stack traces of native code, which nothing here asks for, take elfutils and what that needs: 47 MiB.
      enableDwarf = false;
    }).overrideAttrs
      (previous: {
        postInstall = previous.postInstall + ''
          find $out/lib \( -name '*.a' -o -name '*.hi' -o -name 'ghc-iserv*' \) -delete
          rm -r $doc/share/doc/ghc/*
          sed -i -E 's|"${builtins.storeDir}/[^"]*/bin/([^"/]*)"|"\1"|g' "$settingsFile"
        '';
      });
  # A package names the directories of all that was there as it was built, headers too, which only a C compiler reads. Those that have a library of its own stay.
  withoutHeaders = ''
    find $out -path '*/package.conf.d/*.conf' | while read -r description; do
      libraries=$(awk '/^[^ ]/ {on = /^extra-libraries:/; sub(/^[^ ]*/, "")} on' "$description")
      { grep -oE "^ +$NIX_STORE/.*" "$description" || true; } | sort -u | while read -r directory; do
        [[ $directory != $out/* ]] || continue
        for library in $libraries; do [ ! -e "$directory/lib$library.so" ] || continue 2; done
        sed -i "\|^ *$directory$|d" "$description"
      done
    done
    find $out -name '*.dyn_hi' -exec ${lib.getExe pkgs.removeReferencesTo} -t ${lib.getDev pkgs.stdenv.cc.libc} {} +
  '';
in
pkgs.haskellPackages.override (previous: {
  inherit ghc;
  overrides = lib.composeExtensions (previous.overrides or (_: _: { })) (
    final: super: {
      # The build tools come from this set too: with the stock GHC among them (as `nativeGhc`),
      # it shadows the slim one on PATH and every library is compiled against the stock boot packages.
      buildHaskellPackages = final;
      hasStaticLibraries = false;
      ghcWithPackages = super.ghcWithPackages.override {
        installDocumentation = false;
        postBuild = ''
          sed -i 's|"cc"|"${linker}/bin/cc"|g' $out/lib/${ghc.haskellCompilerName}/lib/settings
        '';
      };
      # Its example alone needs string-interpolate, and with it a parser of Haskell.
      fsnotify = pkgs.haskell.lib.overrideCabal super.fsnotify {
        postPatch = "sed -i '/^executable/,$d' fsnotify.cabal";
        isExecutable = false;
        executableHaskellDepends = [ ];
      };
      # Its C finds zlib's headers by the description of the package zlib otherwise.
      streaming-commons = pkgs.haskell.lib.addExtraLibrary super.streaming-commons pkgs.zlib;
      mkDerivation =
        args:
        super.mkDerivation (
          args
          // {
            enableLibraryProfiling = false;
            enableStaticLibraries = false;
            enableSharedExecutables = true;
            configureFlags = args.configureFlags or [ ] ++ [ "--disable-library-vanilla" ];
            preCompileBuildDriver = args.preCompileBuildDriver or "" + ''
              setupCompileFlags+=" -dynamic"
            '';
            postInstall = args.postInstall or "" + withoutHeaders;
            doHaddock = false;
            doCheck = args.doCheck or false;
          }
        );
    }
  );
})
