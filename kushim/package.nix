# Ledgers of events.
_: {
  depends = [
    "aeson"
    "async"
    "blake3"
    "bytestring"
    "cborg"
    "containers"
    "direct-sqlite"
    "directory"
    "facetious"
    "linux-inotify"
    "serialise"
    "sqlite-simple"
    "stm"
    "text"
    "time"
    "transformers"
    "unix"
  ];
  extensions = [
    "AllowAmbiguousTypes"
    "DeriveAnyClass"
  ];
  cSources = [ ./cbits/authorize.c ];
  programs.kushim = {
    depends = [
      "filepath"
      "optparse-applicative"
    ];
    # no collection while idle, as it mostly is
    options = [
      "-threaded"
      "-with-rtsopts=-N2 -I0"
    ];
  };
  tests.options = [ "-with-rtsopts=-N8" ];
  tests.depends = [
    "QuickCheck"
    "filepath"
    "network"
    "process"
    "tasty"
    "tasty-hunit"
    "tasty-quickcheck"
    "temporary"
  ];
}
