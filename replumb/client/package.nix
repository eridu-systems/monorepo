# Haskell sessions that run elsewhere and can be made again from a snapshot, for programs that do without GHC.
_: {
  depends = [
    "aeson"
    "async"
    "blake3"
    "bytestring"
    "containers"
    "facetious"
    "kushim"
    "network"
    "process"
    "replumb-wire"
    "serialise"
    "text"
  ];
  extensions = [ "DeriveAnyClass" ];
}
