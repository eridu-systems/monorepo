# What the Haskell package set of the pin needs to build eridu.systems' packages: one extension of `haskellPackages`, each override with
# why. An override goes when the pin moves past what it works around.
{
  lib,
  pkgs,
  haskellLib,
}:
self: super: {
  # The library under replumb, and so under all that is built on replumb: here, as every set that has replumb needs it.
  dub = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (
        haskellLib.dontCheck (
          self.callCabal2nix "dub" (lib.fileset.toSource {
            root = ../dub;
            fileset = lib.fileset.unions [
              ../dub/dub.cabal
              ../dub/src
              ../dub/test
            ];
          }) { }
        )
      )
    )
  );
  # Structured text and queries of it, under merkavah and in agents' REPLs.
  nisaba = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (
        haskellLib.dontCheck (self.callCabal2nix "nisaba" ../nisaba { })
      )
    )
  );
  # A Haskell REPL, which sessions are. Two at once need more memory than a small builder has: only one with much has the feature.
  replumb =
    (haskellLib.addBuildTools (import ../replumb/nix/programs.nix pkgs) (
      haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
        haskellLib.dontHaddock (
          haskellLib.disableLibraryProfiling (
            haskellLib.dontCheck (
              self.callCabal2nix "replumb" (lib.fileset.toSource {
                root = ../replumb;
                fileset = lib.fileset.unions [
                  ../replumb/replumb.cabal
                  ../replumb/src
                  ../replumb/test
                ];
              }) { }
            )
          )
        )
      )
    )).overrideAttrs
      { requiredSystemFeatures = [ "big-parallel" ]; };
  # What its sessions tell the programs that show them.
  replumb-wire = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (self.callCabal2nix "replumb-wire" ../replumb/wire { })
    )
  );
  # Connections between the programs, under each that has any.
  facetious = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (
        haskellLib.dontCheck (self.callCabal2nix "facetious" ../facetious { })
      )
    )
  );
  # Ledgers of events, under merkavah's channels.
  kushim = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (
        haskellLib.dontCheck (self.callCabal2nix "kushim" ../kushim { })
      )
    )
  );
  # Discord, under merkavah.
  haskcord = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (
        haskellLib.dontCheck (self.callCabal2nix "haskcord" ../haskcord { })
      )
    )
  );
  # Haskell sessions in a process of their own: what reaches one, which does without GHC, and the process, a dynamic executable as replumb-session is.
  replumb-client =
    haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ]
      (
        haskellLib.dontHaddock (
          haskellLib.disableLibraryProfiling (self.callCabal2nix "replumb-client" ../replumb/client { })
        )
      );
  replumb-daemon = haskellLib.enableSharedExecutables (
    haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
      haskellLib.dontHaddock (
        haskellLib.disableLibraryProfiling (
          haskellLib.dontCheck (self.callCabal2nix "replumb-daemon" ../replumb/daemon { })
        )
      )
    )
  );
  # What hekhal's windows are made of, under hekhal and the programs that are windows.
  hekhal-core = haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
    haskellLib.dontHaddock (
      haskellLib.disableLibraryProfiling (
        haskellLib.dontCheck (
          self.callCabal2nix "hekhal-core" ../hekhal/core {
            harfbuzz = pkgs.callPackage ../hekhal/nix/harfbuzz.nix { };
          }
        )
      )
    )
  );
  # Haskell sessions as hekhal's pages, whose values merkavah's pages show too.
  hekhal-replumb =
    haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ]
      (
        haskellLib.dontHaddock (
          haskellLib.disableLibraryProfiling (
            haskellLib.dontCheck (self.callCabal2nix "hekhal-replumb" ../hekhal/replumb { })
          )
        )
      );
  # LaTeX's formulas, which nothing draws yet.
  hekhal-formula =
    haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ]
      (
        haskellLib.dontHaddock (
          haskellLib.disableLibraryProfiling (
            haskellLib.dontCheck (
              self.callCabal2nix "hekhal-formula" ../hekhal/formula {
                ratex_ffi = pkgs.callPackage ../hekhal/nix/ratex.nix { };
              }
            )
          )
        )
      );
  # The windows themselves. glslang compiles their shader into the program.
  hekhal-native = haskellLib.addBuildTool pkgs.buildPackages.glslang (
    haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
      haskellLib.dontHaddock (
        haskellLib.disableLibraryProfiling (
          haskellLib.dontCheck (
            self.callCabal2nix "hekhal-native" ../hekhal/native {
              accesskit = pkgs.callPackage ../hekhal/nix/accesskit.nix { };
              sdl3 = pkgs.callPackage ../hekhal/nix/sdl3.nix { };
            }
          )
        )
      )
    )
  );
  # The program that serves Haskell sessions to them. It is a dynamic executable: a static one makes the interpreter load a second copy of every library.
  replumb-session = haskellLib.enableSharedExecutables (
    haskellLib.appendConfigureFlags [ "--ghc-option=-Werror" "--ghc-option=-haddock" ] (
      haskellLib.dontHaddock (
        haskellLib.disableLibraryProfiling (
          haskellLib.dontCheck (self.callCabal2nix "replumb-session" ../replumb/session { })
        )
      )
    )
  );
  # callCabal2nix runs it during evaluation. The unstable one has another Cabal, and so a second copy of the set to evaluate.
  cabal2nix-unstable = pkgs.buildPackages.cabal2nix-unwrapped;
  # Its library imports QuickCheck, bounded below 2.17, which the haskell-updates pin has; pkgs.shellcheck (writeShellApplication's check) is built from it.
  ShellCheck = haskellLib.doJailbreak super.ShellCheck;
  # Its hasSubDirectories test counts a directory's links, which btrfs keeps at 1: the library is fine, the check fails wherever a set is built from source rather than fetched.
  easy-file = haskellLib.dontCheck super.easy-file;
  # 0.3.0.2 doesn't build against openapi3 3.2.5 (its InsOrdHashMap moved); 0.3.0.3 does, and isn't in the pin's Hackage snapshot.
  autodocodec-openapi3 = self.callHackageDirect {
    pkg = "autodocodec-openapi3";
    ver = "0.3.0.3";
    sha256 = "0nsvb3bfc47nvba0bf1aml7wdc1bnhkcgmcqi96bx4l0873aqj30";
  } { };
}
