# The operator's hekhal program: the window's client, its server and the built rc.hs.
{
  pkgs,
  lib,
  merkavah,
  hekhal,
  replumb,
  theme,
  fill,
  ...
}:
let
  # merkavah's package set, which holds the one replumb and hekhal (the
  # `follows` of flake.nix make them this config's): a second copy in the
  # library set would give the interpreter two of each.
  haskellPackages = merkavah.legacyPackages.${pkgs.stdenv.hostPlatform.system};
  sessionPackages = merkavah.lib.sessionPackages;

  # a hekhal program is a configuration: an executable that names the app it
  # runs, built against the libraries of the apps it can run. The server of
  # each is a systemd user service (nixos/hekhal.nix).
  program =
    {
      name,
      library,
      dependencies,
      source,
    }:
    let
      libraries = library.getBuildInputs.haskellBuildInputs ++ [ library ];

      # the window's process, hekhal's client alone: statically linked, so
      # that it doesn't pay the dynamic loader for the interpreter's 200
      # libraries each time
      client = pkgs.haskell.lib.justStaticExecutables (
        pkgs.haskell.lib.overrideCabal haskellPackages.hekhal (_: {
          buildTarget = "exe:hekhal-client";
        })
      );

      # -threaded: a non-threaded runtime freezes the window while a program started with `attach` runs
      package = pkgs.haskell.lib.enableSharedExecutables (
        haskellPackages.linkWithMold (
          haskellPackages.callPackage (
            { mkDerivation }:
            mkDerivation {
              pname = "${name}-program";
              version = "0";
              src = pkgs.linkFarm "${name}-source" {
                "program.cabal" = pkgs.writeText "program.cabal" ''
                  cabal-version: 3.0
                  name:          ${name}-program
                  version:       0
                  build-type:    Simple

                  executable ${name}-server
                    main-is:            Main.hs
                    default-language:   GHC2024
                    default-extensions: OverloadedStrings
                    ghc-options:        -Wall -threaded -optl-Wl,--no-as-needed "-with-rtsopts=-A16m -I0 -xn"
                    build-depends:      ${lib.concatStringsSep ", " ([ "base" ] ++ dependencies)}
                '';
                "Main.hs" = pkgs.writeText "Main.hs" source;
              };
              isLibrary = false;
              isExecutable = true;
              executableHaskellDepends = libraries;
              license = lib.licenses.mit;
            }
          ) { }
        )
      );

      # what the interpreter behind rc.hs needs. It is the server's alone: a
      # window's programs get the client's environment.
      rc = "${pkgs.writeTextDir "hekhal/rc.hs" (builtins.readFile ./hekhal/rc.hs)}/hekhal/rc.hs";
      interpreter = haskellPackages.ghcWithPackages (_: libraries);
      libdir = "${interpreter}/lib/ghc-${haskellPackages.ghc.version}/lib";

      environment = {
        NIX_GHC_LIBDIR = libdir;
        GHC_PACKAGE_PATH = "${libdir}/package.conf.d";
        LANG = "C.UTF-8";
      };

      # the generation of rc.hs, made by the program's own builder
      # in the interpreter's environment
      generation = import "${replumb}/nix/mk-generation.nix" { inherit (pkgs) runCommand; } {
        name = "${name}-generation";
        inherit rc;
        build = pkgs.writeShellScript "${name}-build-rc" ''
          export NIX_GHC_LIBDIR=${environment.NIX_GHC_LIBDIR}
          export GHC_PACKAGE_PATH=${environment.GHC_PACKAGE_PATH}
          export LANG=${environment.LANG}
          exec ${package}/bin/${name}-server --build-rc "$@"
        '';
      };
      environmentWithGeneration = environment // {
        # built here, so that a window never builds it
        HEKHAL_GENERATION = generation;
      };

      programWithServer = package.overrideAttrs (previous: {
        # the program's window, in front of its server, which a window or its
        # unit starts in the interpreter's environment. The server stays two
        # directories below $out, which names the socket
        # (Hekhal.Internal.Client.socketPath).
        nativeBuildInputs = previous.nativeBuildInputs ++ [ pkgs.makeBinaryWrapper ];
        postInstall = (previous.postInstall or "") + ''
          cp ${client}/bin/hekhal-client $out/bin/${name}
          mkdir $out/libexec
          mv $out/bin/${name}-server $out/libexec
          makeWrapper $out/libexec/${name}-server $out/bin/${name}-server \
            --inherit-argv0 \
            --add-flags "--rc ${rc}" \
            ${lib.concatStringsSep " \\\n            " (
              # a dev shell that a window is opened from has a NIX_GHC_LIBDIR of its own
              lib.mapAttrsToList (
                variable: value: "--set ${variable} ${lib.escapeShellArg value}"
              ) environmentWithGeneration
            )}
        '';
      });
    in
    # the wrapper runs the program's own window, not a copy, since a window
    # names its socket and the server it expects by its executable
    pkgs.runCommand name
      {
        nativeBuildInputs = [ pkgs.makeBinaryWrapper ];
        passthru.unwrapped = programWithServer;
      }
      ''
        mkdir -p $out/bin
        ln -s ${programWithServer}/bin/${name}-server $out/bin/${name}-server
        # util-linux for setsid
        makeWrapper ${programWithServer}/bin/${name} $out/bin/${name} \
          --prefix PATH : ${lib.makeBinPath [ pkgs.util-linux ]}
      '';

  # the operator's haskshell functions, a library of its own because rc.hs is
  # one module and can only import libraries
  haskshellFunctions =
    haskellPackages:
    haskellPackages.linkWithMold (
      haskellPackages.callPackage (
        { mkDerivation }:
        mkDerivation {
          pname = "haskshell-functions";
          version = "0";
          enableLibraryProfiling = false;
          # the documentation stays in the interfaces, for `docOf` and `browse`
          configureFlags = [ "--ghc-option=-haddock" ];
          src = pkgs.linkFarm "haskshell-functions-source" {
            "haskshell-functions.cabal" = pkgs.writeText "haskshell-functions.cabal" ''
              cabal-version: 3.0
              name:          haskshell-functions
              version:       0
              build-type:    Simple

              library
                exposed-modules:    Haskshell
                default-language:   GHC2024
                default-extensions: OverloadedStrings
                ghc-options:        -Wall
                build-depends:      base, directory, filepath, replumb, text
            '';
            "Haskshell.hs" = fill ./hekhal/Haskshell.hs;
          };
          libraryHaskellDepends = [
            haskellPackages.hekhal
          ]
          ++ haskellPackages.hekhal.getBuildInputs.haskellBuildInputs
          # what a statement may import besides
          ++ (with haskellPackages; [
            aeson
            attoparsec-aeson
            autodocodec-openapi3
            cmdargs
            facetious
            hekhal-replumb
            http-client-tls
            JuicyPixels
            kushim
            nisaba
            pcre2
            random
            regex-tdfa
            serialise
            stm-containers
            unliftio-core
            warp
            wuss
          ]);
          license = lib.licenses.mit;
        }
      ) { }
    );
in
{
  # hekhal in a window, which takes the name `hekhal` from the terminal's: foot opens that one by its path
  hk = lib.hiPrio (
    hekhal.lib.hk {
      inherit haskellPackages sessionPackages;
      main = fill ./hekhal/Main.hs;
      libraries = packages: [
        packages.hekhal-replumb
        packages.merkavah-hekhal
      ];
      sessionLibraries = packages: [ (haskshellFunctions packages) ];
      # The ledger of windows stays beside itself as an older hk left it, to go back to.
      before = ''
        ledger=''${XDG_STATE_HOME:-$HOME/.local/state}/hekhal/ledger.db
        before=$ledger-2026-12-28
        if [ -e "$ledger" ] && [ ! -e "$before" ]; then
          { rm -f "$before-part" && (umask 077 && ${pkgs.sqlite}/bin/sqlite3 -cmd '.timeout 5000' "$ledger" ".backup '$before-part'") && mv "$before-part" "$before"; } || { echo "hk doesn't start, as it can't keep a copy of $ledger" >&2; exit 1; }
        fi
      '';
      fonts =
        let
          file = font: name: "${font.package}/share/fonts/truetype/${name}.ttf";
        in
        hekhal.lib.fonts {
          prose = {
            Thin = file theme.fonts.sansSerif "LibreFranklin-Thin";
            Regular = file theme.fonts.sansSerif "LibreFranklin-Regular";
            Bold = file theme.fonts.sansSerif "LibreFranklin-Bold";
            ThinItalic = file theme.fonts.sansSerif "LibreFranklinItalic-ThinItalic";
            Italic = file theme.fonts.sansSerif "LibreFranklinItalic-Italic";
            BoldItalic = file theme.fonts.sansSerif "LibreFranklinItalic-BoldItalic";
          };
          # it has no italics, and we don't have its thin cut
          code = rec {
            Regular = file theme.fonts.mono "TX-02-Data-Regular";
            Bold = file theme.fonts.mono "TX-02-Data-Bold";
            Italic = Regular;
            BoldItalic = Bold;
          };
        };
    }
  );

  # the shell, opening in the history view; everything of the user's is in
  # hekhal/rc.hs
  hekhal = program {
    name = "hekhal";
    library = haskshellFunctions haskellPackages;
    dependencies = [
      "hekhal"
      "haskshell-functions"
    ];
    source = ''
      module Main (main) where

      import Hekhal.Shell qualified as Shell

      main :: IO ()
      main = Shell.main
    '';
  };
}
