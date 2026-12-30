# The program that a person has for their agents, in a terminal and in a window, and what sets them up.
_: {
  depends = [
    "aeson"
    "async"
    "bytestring"
    "containers"
    "directory"
    "facetious"
    "filepath"
    "http-client"
    "kushim"
    "merkavah"
    "process"
    "text"
    "time"
    "unix"
  ];
  extensions = [
    "AllowAmbiguousTypes"
    "DeriveAnyClass"
  ];
  programs = {
    merkavah = {
      directory = ./terminal;
      depends = [
        "haskeline"
        "optparse-applicative"
      ];
    };
    merkavah-window = {
      directory = ./window;
      depends = [
        "hekhal-core"
        "hekhal-native"
        "merkavah-hekhal"
        "stm"
      ];
      options = [
        "-threaded"
        "-with-rtsopts=-A64m -I0 -xn -N2"
      ];
    };
  };
  tests.depends = [
    "tasty"
    "tasty-hunit"
    "temporary"
  ];
}
