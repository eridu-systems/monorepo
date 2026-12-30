# What an agent's statements can do that takes its Haskell session.
_: {
  depends = [
    "bytestring"
    "containers"
    "crypton-connection"
    "data-default"
    "directory"
    "filepath"
    "haskcord"
    "http-client"
    "http-client-tls"
    "http-types"
    "kushim"
    "merkavah"
    "process"
    "ram"
    "replumb"
    "serialise"
    "text"
    "time"
    "tls"
    "transformers"
  ];
  extensions = [ "DeriveAnyClass" ];
}
