# Merkavah's packages, checks and dev shell, a part of the repository's flake.
{
  self,
  pkgs,
  hk,
}:
let
  hekhal = ../hekhal;
  lib = pkgs.lib;
  fonts = pkgs.callPackage (hekhal + "/nix/fonts.nix") { } { };
  hiedbShellHook = ''
    export HIEDB=$PWD/.hiedb
    [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
  '';
  sourceOf =
    root: files:
    lib.fileset.toSource {
      inherit root;
      fileset = lib.fileset.unions files;
    };
  interpreterBase = import ../nix/interpreter.nix pkgs;
  # Nothing profiles the packages under development, in any package set, or builds their HTML documentation; but the compiler keeps their
  # documentation in the interfaces (`-haddock`), which `docOf` of the interpreter reads.
  # Two at once need more memory than a small builder has: only one with much has the feature.
  developed =
    package:
    pkgs.haskell.lib.appendConfigureFlag (pkgs.haskell.lib.dontHaddock (
      pkgs.haskell.lib.disableLibraryProfiling (
        package.overrideAttrs { requiredSystemFeatures = [ "big-parallel" ]; }
      )
    )) "--ghc-option=-haddock";
  # What the packages under development depend on is not tested either.
  dependency = package: developed (pkgs.haskell.lib.dontCheck package);
  # The sets that tests and checks run against build their dependencies unoptimised, as cabal.project does for the packages themselves.
  packagesWith =
    base: wrap: optimised:
    let
      dependencyWith =
        package:
        if optimised then dependency package else pkgs.haskell.lib.disableOptimization (dependency package);
      own =
        package: wrap (pkgs.haskell.lib.appendConfigureFlag (developed package) "--ghc-options=-Werror");
    in
    base.extend (
      final: previous: {
        replumb =
          if optimised then previous.replumb else pkgs.haskell.lib.disableOptimization previous.replumb;
        hekhal = pkgs.haskell.lib.addBuildTools (dependencyWith (
          final.callCabal2nix "hekhal" (import ../nix/source.nix lib "hekhal" hekhal) {
            vterm = pkgs.libvterm-neovim;
          }
        )) (import (hekhal + "/nix/programs.nix") pkgs);
        merkavah = own (
          final.callCabal2nix "merkavah" (sourceOf ./. [
            ./merkavah.cabal
            ./cbits
            ./demo
            ./measure
            ./src
            ./windows
          ]) { }
        );
        merkavah-here = own (
          final.callCabal2nix "merkavah-here" (sourceOf ./here [
            ./here/merkavah-here.cabal
            ./here/src
          ]) { }
        );
        merkavah-mcp = own (
          final.callCabal2nix "merkavah-mcp" (sourceOf ./mcp [
            ./mcp/merkavah-mcp.cabal
            ./mcp/src
          ]) { }
        );
        merkavah-app = own (
          final.callCabal2nix "merkavah-app" (sourceOf ./app [
            ./app/merkavah-app.cabal
            ./app/src
            ./app/terminal
            ./app/window
          ]) { }
        );
        merkavah-hekhal = own (
          final.callCabal2nix "merkavah-hekhal" (sourceOf ./hekhal [
            ./hekhal/merkavah-hekhal.cabal
            ./hekhal/src
          ]) { }
        );
      }
    );
  packages = packagesWith pkgs.haskellPackages pkgs.haskell.lib.dontCheck true;
  sessionPackages = packagesWith interpreterBase pkgs.haskell.lib.dontCheck true;
  withTests = packagesWith pkgs.haskellPackages (package: package) false;
  shared = pkgs.haskell.lib.enableSharedExecutables;
  release = pkgs.callPackage ./nix/release.nix { } {
    haskellPackages = sessionPackages;
    inherit fonts;
    app = pkgs.haskell.lib.justStaticExecutables packages.merkavah-app;
    inherit hekhal;
  };
  ubuntu = pkgs.callPackage ./nix/ubuntu-test.nix { inherit site; };
  # for tests of windows
  desktop = import (hekhal + "/nix/test-desktop.nix") { inherit pkgs; };
  site =
    url:
    pkgs.callPackage ./nix/site.nix { } {
      package = release;
      pieces = [
        {
          name = "window";
          files = [
            "bin"
            "programs/merkavah"
            "programs/merkavah-window"
            "programs/merkavah-window.bin"
            "window/fonts"
            "window/fonts.conf"
            "window/decorations"
            "window/locale"
            "lib/libvulkan.so.1"
            "lib/libX11-xcb.so.1"
            "lib/locale-archive"
          ];
        }
        {
          name = "drivers";
          files = [ "window/drivers" ];
        }
      ];
      inherit url;
    };
  hearing = import ./nix/hearing.nix { inherit pkgs; };
  # It finds no fonts by itself, and falls back to those named.
  resvg =
    pkgs.runCommand "resvg"
      {
        nativeBuildInputs = [ pkgs.makeWrapper ];
        meta.mainProgram = "resvg";
      }
      ''
        makeWrapper ${lib.getExe pkgs.resvg} $out/bin/resvg --add-flags '--skip-system-fonts --use-fonts-dir ${pkgs.dejavu_fonts}/share/fonts --font-family "DejaVu Sans" --sans-serif-family "DejaVu Sans" --serif-family "DejaVu Serif" --monospace-family "DejaVu Sans Mono"'
      '';
  # What a hidden screen is made of.
  screenTools = pkgs.symlinkJoin {
    name = "merkavah-screen-tools";
    paths = [
      pkgs.sway
      pkgs.grim
      pkgs.dbus
      pkgs.at-spi2-core
    ];
  };
  # what the tests of PDFs make their documents with, and check formulas by
  tex = pkgs.texliveSmall.withPackages (p: [
    p.cm-super
    p.doublestroke
    p.fontaxes
    p.lm
    p.mathabx
    p.mathabx-type1
    p.mathtools
    p.mweights
    p.newtx
    p.rsfs
    p.stmaryrd
    p.tex-gyre
    p.xkeyval
    p.xstring
  ]);
  # Every package built once, with the tests, where the checks that run them find it: the same path in each build, which cabal's cache keys on.
  treeChecks =
    let
      buildTree = devShell.overrideAttrs (_: {
        name = "merkavah-build-tree";
        requiredSystemFeatures = [ "big-parallel" ];
        buildCommand = ''
          cp -r ${self} source
          chmod -R u+w source
          cd source
          export HOME=$TMPDIR
          mkdir -p $HOME/.config/cabal
          echo 'active-repositories: :none' > $HOME/.config/cabal/config
          # In the file, not on a command line: a flag given to one cabal command only makes the next compile everything again.
          printf 'program-options\n  ghc-options: -fno-write-ide-info\n' > cabal.project.local
          cabal build all --enable-tests --offline
          mkdir test-bin
          for suite in merkavah-spec merkavah-hekhal-spec merkavah-app-spec merkavah-mcp-spec; do
            ln -s "$(cabal list-bin --enable-tests "test:$suite" --offline)" test-bin/$suite
          done
          mkdir $out
          cp -a . $out/source
        '';
      });
      inBuiltTree =
        name: script:
        devShell.overrideAttrs (_: {
          name = "merkavah-${name}";
          HEKHAL_FONTS = fonts;
          buildCommand = ''
            cp -a ${buildTree}/source source
            chmod -R u+w source
            cd source
            export HOME=$TMPDIR
            mkdir -p $HOME/.config/cabal
            echo 'active-repositories: :none' > $HOME/.config/cabal/config
            export XDG_RUNTIME_DIR=$TMPDIR
            ${script}
            touch $out
          '';
        });
    in
    {
      spec = inBuiltTree "spec" ''
        test-bin/merkavah-spec
      '';
      hekhal-spec = inBuiltTree "hekhal-spec" ''
        test-bin/merkavah-hekhal-spec
      '';
      # One of the tests takes longer than all others. They can't run at once in one process, as they share servers.
      mcp-spec = inBuiltTree "mcp-spec" ''
        test-bin/merkavah-mcp-spec --pattern '/ten thousand pushes/' &
        test-bin/merkavah-mcp-spec --pattern '!/ten thousand pushes/'
        wait $!
      '';
      app-spec = inBuiltTree "app-spec" ''
        test-bin/merkavah-app-spec
      '';
    };
  devShell = withTests.shellFor {
    packages = p: [
      p.merkavah
      p.merkavah-here
      p.merkavah-mcp
      p.merkavah-hekhal
      p.merkavah-app
    ];
    # replumb and hekhal are built from ../replumb and ../hekhal into the package database; to compile one with cabal alongside,
    # add `packages: ../replumb` to the gitignored cabal.project.local.
    shellHook = ''
      export HEKHAL_FONTS=${fonts}
      ${hiedbShellHook}
    '';
    nativeBuildInputs = [
      withTests.cabal-install
      (shared withTests.replumb)
      withTests.fourmolu
      withTests.hiedb
      pkgs.bubblewrap
      pkgs.chromium
      pkgs.dash
      pkgs.ffmpeg-headless
      pkgs.mupdf-headless
      pkgs.git
      pkgs.jq
      resvg
      pkgs.ripgrep
      pkgs.socat
      pkgs.util-linux
      tex
      # what the tests of the hidden screen open: a GTK 3 program, a GTK 4 one and one with AccessKit
      pkgs.mousepad
      pkgs.zenity
      hk
    ];
    MERKAVAH_SCREEN_TOOLS = screenTools;
    # Chromium aborts without a font, which a build's sandbox has none of
    FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.dejavu_fonts ]; };
    MERKAVAH_HEARING = hearing;
    MERKAVAH_TWO_VOICES = hearing.twoVoices;
  };
in
{
  # An agent, from its Haskell file: `{ name, main }`.
  lib.agent =
    arguments:
    pkgs.callPackage ./nix/agent.nix { } ({ haskellPackages = sessionPackages; } // arguments);
  # The package set with the one replumb and hekhal, for programs that link them with merkavah's packages.
  legacyPackages.x86_64-linux = packages;
  # The same packages of ../nix/interpreter.nix, for the statements of sessions.
  lib.sessionPackages = sessionPackages;
  packages.x86_64-linux = {
    default = packages.merkavah;
    # with what its screen is made of
    merkavah-windows = pkgs.writeShellScriptBin "merkavah-windows" ''
      export MERKAVAH_SCREEN_TOOLS=${screenTools}
      exec ${sessionPackages.merkavah}/bin/merkavah-windows "$@"
    '';
    # Tries an agent with a real model, as a user who may read relayer's key.
    merkavah-live = self.lib.agent {
      name = "merkavah-live";
      main = ./nix/live.hs;
    };
    merkavah-release = release;
    merkavah-site = site "https://merkavah.eridu.systems";
    merkavah-try = pkgs.callPackage ./nix/try.nix { inherit site; };
  };
  # VMs, which need KVM. Slow, so CI runs them nightly and on request, and `nix flake check` skips this output.
  slowChecks.x86_64-linux = {
    stranger = pkgs.callPackage ./nix/stranger-test.nix { inherit site; };
    stranger-window = pkgs.callPackage ./nix/stranger-window-test.nix { inherit site desktop; };
    try = pkgs.callPackage ./nix/try-test.nix {
      inherit (self.packages.x86_64-linux) merkavah-try;
    };
    ubuntu = ubuntu {
      release = "resolute/release-20261212/ubuntu-26.04-server-cloudimg-amd64.img";
      sha256 = "3deac6366b7ab3a2f0c60e96292362ec707ea245c8a5d3cbdff02f5afaa6f1c0";
      script = ./nix/ubuntu-test/ubuntu.sh;
    };
    # without a graphics card
    ubuntu-window = ubuntu {
      release = "noble/release-20261213/ubuntu-24.04-server-cloudimg-amd64.img";
      sha256 = "ce8aacfc51dca2628edf87901336f21d0443bb9961d8523e727f33d76c2c77e2";
      script = ./nix/ubuntu-test/ubuntu-window.sh;
      programs = desktop ++ [ (import ./nix/stranger-test pkgs).window ];
    };
  };
  checks.x86_64-linux = {
    agent = pkgs.callPackage ./nix/agent-test.nix { inherit (self.lib) agent; };
    mcp = pkgs.callPackage ./nix/mcp-test.nix { inherit (self.lib) agent; };
    become = pkgs.callPackage ./nix/become-test.nix { inherit (self.lib) agent; };
    rewind = pkgs.callPackage ./nix/rewind-test.nix { haskellPackages = sessionPackages; };
  }
  // treeChecks;
  devShells.x86_64-linux.default = devShell;
}
