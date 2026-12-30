# A session of replumb's for programs that show it, over facetious.
_: {
  depends = [
    "bytestring"
    "containers"
    "directory"
    "facetious"
    "network"
    "replumb"
    "replumb-wire"
    "serialise"
    "stm"
    "text"
  ];
  programs.replumb-session = {
    interprets = true;
    depends = [
      "filepath"
      "optparse-applicative"
    ];
    options = [
      "-threaded"
      "-rtsopts"
      "-with-rtsopts=-A16m -I0 -xn --disable-delayed-os-memory-return"
    ];
  };
  tests = {
    depends = [
      "async"
      "tasty"
      "tasty-hunit"
      "temporary"
    ];
    options = [ ];
    interprets = true;
  };
}
