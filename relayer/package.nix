# The load balancer for AI accounts.
pkgs: {
  depends = [
    "aeson"
    "async"
    "bytestring"
    "case-insensitive"
    "containers"
    "crypton"
    "direct-sqlite"
    "directory"
    "filepath"
    "http-client"
    "http-client-tls"
    "http-types"
    "network"
    "process"
    "ram"
    "scientific"
    "sqlite-simple"
    "stm"
    "temporary"
    "text"
    "time"
    "unix"
    "uuid"
    "wai"
    "warp"
    "zstd"
  ];
  programs.relayer.depends = [ "optparse-applicative" ];
  tests = {
    options = [ "-with-rtsopts=-N8" ];
    depends = [
      "tasty"
      "tasty-hunit"
    ];
    # They start `relayer mcp-shim` and stand-ins for `claude` and `agy`, and some run the real `agy` against a stand-in for the Gemini API.
    withPrograms = true;
    # one waits for three minutes, the other measures
    slow = [
      "LateResultSpec"
      "OverheadSpec"
    ];
    files = [ ./scripts/smoke ];
    path = [
      pkgs.curl
      pkgs.jq
    ];
    environment = {
      RELAYER_AGY = pkgs.lib.getExe' (pkgs.callPackage ./nix/agy.nix { }) "agy";
      RELAYER_CLAUDE = pkgs.lib.getExe (
        pkgs.callPackage ./nix/claude-code-patched.nix {
          claude-code = pkgs.callPackage ./nix/claude-code.nix { };
        }
      );
    };
  };
}
