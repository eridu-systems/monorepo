# The package set of the agents' interpreter. It loads only dynamic libraries and reads documentation from their interface files,
# so its GHC and the packages it loads skip profiling, static libraries and their interface files, and HTML docs.
pkgs:
let
  lib = pkgs.lib;
  # Its settings name the C compiler without a path, so that gcc is not in the closure: a build finds stdenv's, and the runtime's GHC has `linker`.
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
in
pkgs.haskellPackages.override (previous: {
  inherit ghc;
  overrides = lib.composeExtensions (previous.overrides or (_: _: { })) (
    final: super: {
      # The build tools come from this set too: with the stock GHC among them (as `nativeGhc`),
      # it shadows the slim one on PATH and every library is compiled against the stock boot packages.
      buildHaskellPackages = final;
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
            doHaddock = false;
            doCheck = false;
          }
        );
    }
  );
})
