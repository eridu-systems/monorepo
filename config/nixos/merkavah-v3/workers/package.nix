# The tasks of the message board, their workers, and what these build and test with.
pkgs: {
  depends = [
    "aeson"
    "async"
    "bytestring"
    "containers"
    "directory"
    "facetious"
    "filepath"
    "haskcord"
    "http-client"
    "http-client-tls"
    "kushim"
    "merkavah"
    "merkavah-here"
    "replumb"
    "text"
    "time"
  ];
  extensions = [ "DeriveAnyClass" ];
  tests = {
    # a fake model
    beside = [ ../../../../merkavah/test ];
    depends = [
      "http-types"
      "process"
      "stm"
      "tasty"
      "tasty-hunit"
      "temporary"
      "wai"
      "wai-extra"
      "warp"
    ];
    path = [
      pkgs.gitMinimal
      pkgs.util-linux
    ];
  };
}
