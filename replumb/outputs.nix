# replumb's part of the repository's flake: its packages, dev shell and checks.
{ pkgs, ... }:
let
  inherit (pkgs) lib;
  project = import ../nix/project.nix pkgs [
    "replumb"
    "replumb-client"
    "replumb-daemon"
    "replumb-session"
    "replumb-wire"
  ];
in
lib.recursiveUpdate project {
  packages.x86_64-linux.daemon = pkgs.callPackage ./nix/daemon.nix { } {
    haskellPackages = import ../nix/interpreter.nix pkgs;
  };
}
