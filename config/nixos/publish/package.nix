# The library of `publish`.
pkgs: {
  depends = [
    "aeson"
    "autodocodec"
    "bytestring"
    "containers"
    "directory"
    "filepath"
    "merkavah"
    "temporary"
    "text"
    "typed-process"
  ];
  tests = {
    depends = [
      "tasty"
      "tasty-hunit"
    ];
    path = [
      pkgs.gitMinimal
      pkgs.gitleaks
      pkgs.gnutar
      pkgs.gzip
      pkgs.openssh
    ];
    environment.RULES = ./rules.toml;
  };
}
