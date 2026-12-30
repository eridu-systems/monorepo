# The program of an agent, as ./agent.nix makes it, against a fake model: it calls its tool, whose session knows the agent, is made again with what was bound once both have been killed, and goes on while only the agent has.
{
  lib,
  runCommand,
  procps,
  pkgs,
  agent,
}:
runCommand "merkavah-agent"
  {
    nativeBuildInputs = [
      procps
      (import ./fake-messages.nix pkgs "agent-test-model" ./agent-test-model.hs)
    ];
  }
  ''
    export HOME=$TMPDIR MERKAVAH_LEDGER=$TMPDIR/ledger.db
    timeout 240 agent-test-model ${
      lib.getExe (agent {
        name = "tester";
        main = ./agent-test.hs;
      })
    }
    touch $out
  ''
