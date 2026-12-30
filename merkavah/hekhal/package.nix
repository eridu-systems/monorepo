# Pages of hekhal's for the agents of Merkavah.
pkgs: {
  depends = [
    "aeson"
    "async"
    "containers"
    "directory"
    "dub"
    "facetious"
    "filepath"
    "haskcord"
    "hekhal-core"
    "kushim"
    "merkavah"
    "serialise"
    "stm"
    "text"
    "time"
    "unix"
  ];
  extensions = [
    "AllowAmbiguousTypes"
    "DeriveAnyClass"
    "ViewPatterns"
  ];
  tests = {
    depends = [
      "tasty"
      "tasty-hunit"
      "temporary"
    ];
    environment.HEKHAL_FONTS = pkgs.callPackage ../../hekhal/nix/fonts.nix { } { };
  };
}
