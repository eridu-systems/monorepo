# An agent that changes its own program, against a fake model: a `main.hs` that doesn't compile is thrown at its statement, one that does becomes it, and one that dies is taken back. Then a deploy's check of it, which makes the program aside and has nothing to say.
{
  lib,
  runCommand,
  coreutils,
  pkgs,
  agent,
}:
let
  program = lib.getExe (agent {
    name = "tester";
  });
in
runCommand "merkavah-become"
  {
    nativeBuildInputs = [
      (import ./fake-messages.nix pkgs "become-test-model" ./become-test-model.hs)
    ];
  }
  ''
    export HOME=$TMPDIR MERKAVAH_LEDGER=$TMPDIR/ledger.db MERKAVAH_BRANCH=tester MERKAVAH_MAIN=$TMPDIR/main.hs MERKAVAH_BUILT=$TMPDIR/built
    cp --no-preserve=mode ${./become-test.hs} main.hs
    timeout 600 become-test-model ${program}
    said=$(env -i PATH=${lib.makeBinPath [ coreutils ]} LANG=C.UTF-8 HOME=$HOME MERKAVAH_LEDGER=$MERKAVAH_LEDGER MERKAVAH_BRANCH=tester MERKAVAH_MAIN=$MERKAVAH_MAIN MERKAVAH_BUILT=$TMPDIR/aside ${program} check)
    [ -z "$said" ] && [ -x aside/new ]
    touch $out
  ''
