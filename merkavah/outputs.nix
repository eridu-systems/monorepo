# Merkavah's packages, checks and dev shell, a part of the repository's flake.
{ self, pkgs }:
let
  hekhal = ../hekhal;
  inherit (pkgs) lib;
  fonts = pkgs.callPackage (hekhal + "/nix/fonts.nix") { } { };
  packages = pkgs.haskellPackages;
  sessionPackages = import ../nix/interpreter.nix pkgs;
  tools = import ./nix/tools.nix pkgs;
  project = import ../nix/project.nix pkgs [
    "merkavah"
    "merkavah-app"
    "merkavah-hekhal"
    "merkavah-here"
    "merkavah-mcp"
  ];
  release = pkgs.callPackage ./nix/release.nix { } {
    haskellPackages = sessionPackages;
    inherit fonts hekhal;
    app = pkgs.symlinkJoin {
      name = "merkavah-app";
      paths = lib.attrValues packages.merkavah-app.programs;
    };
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
in
lib.recursiveUpdate project {
  # An agent, from its Haskell file: `{ name, main }`.
  lib.agent =
    arguments:
    pkgs.callPackage ./nix/agent.nix { } ({ haskellPackages = sessionPackages; } // arguments);
  # The package set with the one replumb and hekhal, for programs that link them with merkavah's packages.
  legacyPackages.x86_64-linux = packages;
  # The same packages of ../nix/interpreter.nix, for the statements of sessions.
  lib.sessionPackages = sessionPackages;
  packages.x86_64-linux = {
    # with what its screen is made of
    merkavah-windows = pkgs.writeShellScriptBin "merkavah-windows" ''
      export MERKAVAH_SCREEN_TOOLS=${tools.screen}
      exec ${sessionPackages.merkavah.programs.merkavah-windows}/bin/merkavah-windows "$@"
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
      inherit desktop;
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
    agents = pkgs.callPackage ./nix/agents-test.nix { inherit (self.lib) agent; };
    mcp = pkgs.callPackage ./nix/mcp-test.nix { inherit (self.lib) agent; };
    become = pkgs.callPackage ./nix/become-test.nix { inherit (self.lib) agent; };
    rewind = pkgs.callPackage ./nix/rewind-test.nix { haskellPackages = sessionPackages; };
  };
}
