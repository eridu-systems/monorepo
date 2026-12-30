# An agent's Haskell session as it was over a hundred steps ago, after everything but its ledger is gone and a library that it used has another version.
{
  lib,
  callPackage,
  procps,
  runCommand,
  runtimeShell,
  util-linux,
  haskellPackages,
}:
let
  compiler = haskellPackages.ghcWithPackages (packages: [ packages.merkavah ]);
  program = runCommand "rewind-test" { nativeBuildInputs = [ compiler ]; } ''
    mkdir -p $out/bin objects
    ghc -XGHC2024 -XBlockArguments -XDuplicateRecordFields -XNamedFieldPuns -XNoFieldSelectors -XOverloadedRecordDot -XOverloadedStrings -Wall -Werror -threaded -dynamic -no-hs-main ${
      callPackage ./main.nix { } haskellPackages.ghc
    } -outputdir objects -o $out/bin/rewind-test ${./rewind-test/Main.hs}
  '';
  sessionWith =
    version: source:
    let
      barley = runCommand "barley-source" { } ''
        mkdir -p $out/Barley
        substitute ${./rewind-test/barley.cabal} $out/barley.cabal --replace-fail VERSION ${version}
        cp ${source} $out/Barley.hs
        cp ${./rewind-test/hidden.hs} $out/Barley/Hidden.hs
      '';
    in
    lib.getExe (
      callPackage ../../replumb/nix/daemon.nix { } {
        haskellPackages = haskellPackages.extend (
          final: _: { barley = final.callCabal2nix "barley" barley { }; }
        );
        libraries = packages: [
          packages.barley
          packages.merkavah-here
        ];
      }
    );
in
runCommand "merkavah-rewind" { nativeBuildInputs = [ procps util-linux ]; } ''
  mkdir before after
  HOME=$PWD/before MERKAVAH_LEDGER=$PWD/before/ledger.db MERKAVAH_SESSION=${sessionWith "1" ./rewind-test/barley-1.hs} ${program}/bin/rewind-test make $PWD/before/ledger.db
  pkill -9 -f 'replumb .*socket'
  cp before/ledger.db* after
  mkdir -p after/.local/share
  cp -r before/.local/share/facetious after/.local/share
  rm -r before
  HOME=$PWD/after MERKAVAH_LEDGER=$PWD/after/ledger.db MERKAVAH_SESSION=${sessionWith "2" ./rewind-test/barley-2.hs} ${program}/bin/rewind-test look $PWD/after/ledger.db
  mkdir -p here there bin
  # another machine, which is another home here: a forwarded socket is a link
  cat > bin/ssh <<EOF
  #!${runtimeShell}
  forward=
  while [ "\$1" != -- ]; do
    [ "\$1" != -L ] || forward=\$2
    shift
  done
  case \$2 in *@barn) ;; *) echo "No such machine" >&2; exit 255 ;; esac
  [ -z "\$forward" ] || ln -s "\''${forward#*:}" "\''${forward%%:*}"
  exec env HOME=$PWD/there ${runtimeShell} -c "\$3"
  EOF
  printf '#!${runtimeShell}\n' > bin/nix
  chmod +x bin/*
  PATH=$PWD/bin:$PATH HOME=$PWD/here MERKAVAH_LEDGER=$PWD/here/ledger.db MERKAVAH_SESSION=${sessionWith "1" ./rewind-test/barley-1.hs} ${program}/bin/rewind-test travel $PWD/here/ledger.db
  touch $out
''
