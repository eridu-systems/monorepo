# relayer's part of the repository's flake: its packages, the pinned CLIs, dev shell and checks.
{
  self,
  pkgs,
}:
let
  agy = pkgs.callPackage ./nix/agy.nix { };
  claude-code-unpatched = pkgs.callPackage ./nix/claude-code.nix { };
  claude-code = pkgs.callPackage ./nix/claude-code-patched.nix {
    claude-code = claude-code-unpatched;
  };
  hp = pkgs.haskellPackages;
  hiedbShellHook = ''
    export HIEDB=$PWD/.hiedb
    [ -d .hie ] && hiedb index .hie >/dev/null 2>&1 || true
  '';
  source = pkgs.haskell.lib.appendConfigureFlag (hp.callCabal2nix "relayer" (pkgs.lib.fileset.toSource
    {
      root = ./.;
      fileset = pkgs.lib.fileset.unions [
        ./relayer.cabal
        ./src
        ./app
        ./test
      ];
    }
  ) { }) "--ghc-options=-Werror";
  relayer = pkgs.haskell.lib.justStaticExecutables (pkgs.haskell.lib.dontCheck source);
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
          pkgs.lib.makeBinPath [
            pkgs.coreutils
            pkgs.curl
            pkgs.findutils
            pkgs.gnugrep
            pkgs.gnused
            pkgs.jq
          ]
        }
      '';
  devShell = hp.shellFor {
    packages = _: [ source ];
    nativeBuildInputs = [
      hp.cabal-install
      hp.fourmolu
      hp.hiedb
      agy
      pkgs.curl
      pkgs.git
      pkgs.jq
      pkgs.ripgrep
    ];
    shellHook = hiedbShellHook + ''
      export RELAYER_AGY=${agy}/bin/agy
    '';
    RELAYER_CLAUDE = pkgs.lib.getExe claude-code;
  };
  # The tests start `relayer mcp-shim` and stand-ins for `claude` and `agy`, so they run with the built executable on the PATH, and some run the real `agy` (RELAYER_AGY) against a stand-in for the Gemini API.
  cabalTest =
    name: tests:
    devShell.overrideAttrs (_: {
      name = "relayer-${name}";
      RELAYER_AGY = "${agy}/bin/agy";
      buildCommand = ''
        cp -r ${self} source
        chmod -R u+w source
        cd source
        export HOME=$TMPDIR
        mkdir -p $HOME/.config/cabal
        echo 'active-repositories: :none' > $HOME/.config/cabal/config
        cabal build all --enable-tests --offline
        export PATH=$(dirname "$(cabal list-bin exe:relayer --offline)"):$PATH
        "$(cabal list-bin test:spec --enable-tests --offline)" --color=never --pattern ${pkgs.lib.escapeShellArg tests}
        touch $out
      '';
    });
in
{
  packages.x86_64-linux.default = relayer;
  packages.x86_64-linux.claude-code = claude-code;
  packages.x86_64-linux.claude-code-unpatched = claude-code-unpatched;
  packages.x86_64-linux.smoke = smoke;
  packages.x86_64-linux.agy = agy;
  devShells.x86_64-linux.default = devShell;
  checks.x86_64-linux.smoke = smoke;
  checks.x86_64-linux.spec = cabalTest "spec" "!/after the 180 seconds/";
  # it waits for three minutes
  slowChecks.x86_64-linux.late-result = cabalTest "late-result" "/after the 180 seconds/";
}
