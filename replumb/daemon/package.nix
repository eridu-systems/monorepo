# The process that replumb's sessions run in.
_: {
  depends = [
    "async"
    "binary"
    "bytestring"
    "containers"
    "directory"
    "facetious"
    "filepath"
    "ghc"
    "ghc-boot-th"
    "kushim"
    "replumb"
    "replumb-client"
    "serialise"
    "stm"
    "temporary"
    "text"
    "time"
  ];
  programs.replumb = {
    interprets = true;
    depends = [ "network" ];
    options = [
      "-threaded"
      "-rtsopts"
      "-with-rtsopts=-A16m -F1.2 -I0 -xn --disable-delayed-os-memory-return"
    ];
  };
  tests = {
    depends = [
      "tasty"
      "tasty-hunit"
    ];
    options = [ "-with-rtsopts=-T -N8" ];
    interprets = true;
  };
}
