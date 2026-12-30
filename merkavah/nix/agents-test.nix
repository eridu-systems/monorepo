# Two agents, each a process in a directory of its own, find each other on their ledger and talk, against a fake model. One is killed, and hears what it was told meanwhile once it is started again.
{
  lib,
  runCommand,
  pkgs,
  agent,
}:
runCommand "merkavah-agents"
  {
    nativeBuildInputs = [
      (import ./fake-messages.nix pkgs "agents-test-model" ./agents-test-model.hs)
    ];
  }
  ''
    export HOME=$TMPDIR MERKAVAH_LEDGER=$TMPDIR/ledger.db
    timeout 240 agents-test-model ${
      lib.getExe (agent {
        name = "tester";
        main = ./agents-test.hs;
      })
    }
    touch $out
  ''
