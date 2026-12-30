# What people and agents say of our software, received and kept.
_: {
  depends = [
    "bytestring"
    "containers"
    "dub"
    "http-types"
    "iproute"
    "kushim"
    "merkavah"
    "serialise"
    "text"
    "time"
    "wai"
  ];
  extensions = [ "DeriveAnyClass" ];
  programs = {
    feedback-append.directory = ./append;
    feedback-server = {
      directory = ./serve;
      depends = [
        "network"
        "warp"
      ];
    };
  };
  tests.depends = [
    "async"
    "directory"
    "facetious"
    "filepath"
    "haskcord"
    "http-client"
    "merkavah-here"
    "tasty"
    "tasty-hunit"
    "temporary"
    "warp"
  ];
}
