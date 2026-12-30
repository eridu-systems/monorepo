# An agent as a program, `bin/NAME`: its Haskell file, whose `main` runs it, compiled against `merkavah` and `libraries`, with the program of its sessions, whose statements may import those too.
# Without a `main` it is one that compiles the agent's own as it starts, `$MERKAVAH_MAIN`, into `$MERKAVAH_BUILT`, so that the agent on `$MERKAVAH_BRANCH` can change what it is; `NAME check` is for before a deploy (./agent-runner.hs).
{
  lib,
  callPackage,
  ghc,
  runCommand,
  stdenv,
  makeBinaryWrapper,
  writeShellScript,
}:
{
  haskellPackages,
  name,
  main ? null,
  libraries ? _: [ ],
}:
let
  compiler = haskellPackages.ghcWithPackages (packages: [ packages.merkavah ] ++ libraries packages);
  options = "-dynamic -no-hs-main ${
    callPackage ./main.nix { } haskellPackages.ghc
  } ${toString (import ./ghc-options.nix)}";
  program = runCommand "${name}-program" { nativeBuildInputs = [ compiler ]; } ''
    mkdir -p $out/bin objects
    ghc ${options} -Werror -outputdir objects -o $out/bin/${name} ${
      if main == null then ./agent-runner.hs else main
    }
  '';
  # an agent's statement runs it too, and a session has variables for a GHC of its own
  compile = writeShellScript "${name}-compile" ''
    unset GHC_PACKAGE_PATH GHC_ENVIRONMENT NIX_GHC NIX_GHC_LIBDIR
    exec ${compiler}/bin/ghc ${options} -package-env=- "$@"
  '';
  session = callPackage ../../replumb/nix/daemon.nix { } {
    inherit haskellPackages;
    libraries =
      packages:
      [
        packages.merkavah-here
        packages.aeson
        packages.containers
        packages.text
        packages.time
      ]
      ++ libraries packages;
  };
in
runCommand name
  {
    nativeBuildInputs = [ makeBinaryWrapper ];
    meta.mainProgram = name;
    disallowedRequisites = [
      ghc
      stdenv.cc.cc
    ];
  }
  ''
    makeWrapper ${program}/bin/${name} $out/bin/${name} --set MERKAVAH_SESSION ${lib.getExe session} \
      ${lib.optionalString (
        main == null
      ) "--set MERKAVAH_GHC ${compile} --set MERKAVAH_PROGRAM $out/bin/${name}"}
  ''
