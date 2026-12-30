# relayer's part of the repository's flake: its packages, the pinned CLIs, dev shell and checks.
{ pkgs, ... }:
let
  inherit (pkgs) lib;
  agy = pkgs.callPackage ./nix/agy.nix { };
  claude-code-unpatched = pkgs.callPackage ./nix/claude-code.nix { };
  claude-code = pkgs.callPackage ./nix/claude-code-patched.nix {
    claude-code = claude-code-unpatched;
  };
  project = import ../nix/project.nix pkgs [ "relayer" ];
  smoke =
    pkgs.runCommand "relayer-smoke"
      {
        nativeBuildInputs = [
          pkgs.makeWrapper
          pkgs.shellcheck
        ];
      }
      ''
        shellcheck ${./scripts/smoke}
        install -D ${./scripts/smoke} $out/bin/relayer-smoke
        patchShebangs $out/bin/relayer-smoke
        wrapProgram $out/bin/relayer-smoke --prefix PATH : ${
          lib.makeBinPath [
            pkgs.coreutils
            pkgs.curl
            pkgs.findutils
            pkgs.gnugrep
            pkgs.gnused
            pkgs.jq
          ]
        }
      '';
in
lib.recursiveUpdate project {
  packages.x86_64-linux = {
    default = pkgs.haskellPackages.relayer.programs.relayer;
    inherit
      agy
      claude-code
      claude-code-unpatched
      smoke
      ;
  };
  checks.x86_64-linux = { inherit smoke; };
  # it waits for three minutes
  slowChecks.x86_64-linux.late-result = pkgs.runCommand "relayer-late-result" { } ''
    ${lib.getExe project.tests.x86_64-linux.AgySpec} --pattern '/after the 180 seconds/'
    touch $out
  '';
}
