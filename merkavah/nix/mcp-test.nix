# The program of an agent that has an MCP server, against a fake model: the server's tools are a module of its session, also once both have been killed, and an answer of megabytes costs little.
{
  lib,
  runCommand,
  procps,
  python3,
  agent,
}:
runCommand "merkavah-mcp"
  {
    nativeBuildInputs = [
      procps
      python3
    ];
  }
  ''
    export HOME=$TMPDIR MERKAVAH_LEDGER=$TMPDIR/ledger.db MERKAVAH_BRANCH=tester
    timeout 400 python3 ${./mcp-test.py} ${
      lib.getExe (agent {
        name = "tester";
        main = ./mcp-test.hs;
        libraries = packages: [ packages.merkavah-mcp ];
      })
    }
    touch $out
  ''
