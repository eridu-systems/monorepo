# The program of an agent that has an MCP server, against a fake model: the server's tools are a module of its session, also once both have been killed, and an answer of megabytes costs little.
{
  lib,
  runCommand,
  procps,
  pkgs,
  agent,
}:
let
  program = import ./fake-messages.nix pkgs;
in
runCommand "merkavah-mcp"
  {
    nativeBuildInputs = [
      procps
      (program "mcp-test-model" ./mcp-test-model.hs)
    ];
  }
  ''
    export HOME=$TMPDIR MERKAVAH_LEDGER=$TMPDIR/ledger.db MERKAVAH_BRANCH=tester BARN=${lib.getExe (program "barn" ./barn.hs)}
    timeout 400 mcp-test-model ${
      lib.getExe (agent {
        name = "tester";
        main = ./mcp-test.hs;
        libraries = packages: [ packages.merkavah-mcp ];
      })
    }
    touch $out
  ''
