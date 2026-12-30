# What brings commits to main and deploys them.
pkgs: {
  depends = [
    "containers"
    "eridu-workers"
    "facetious"
    "kushim"
    "merkavah"
    "merkavah-here"
    "process"
    "temporary"
    "text"
    "time"
  ];
  tests = {
    depends = [
      "async"
      "directory"
      "filepath"
      "tasty"
      "tasty-hunit"
    ];
    path = [ pkgs.gitMinimal ];
  };
}
