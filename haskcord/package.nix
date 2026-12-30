# Discord, as a library.
_: {
  depends = [
    "aeson"
    "async"
    "bytestring"
    "containers"
    "crypton"
    "directory"
    "filepath"
    "http-client"
    "http-client-tls"
    "http-types"
    "kushim"
    "network-uri"
    "ram"
    "random"
    "stm"
    "text"
    "time"
    "transformers"
    "unicode-transforms"
    "websockets"
    "wuss"
  ];
  extensions = [
    "AllowAmbiguousTypes"
    "DeriveAnyClass"
  ];
  tests.options = [ "-with-rtsopts=-N8" ];
  tests.depends = [
    "tasty"
    "tasty-hunit"
    "temporary"
    "wai"
    "wai-extra"
    "wai-websockets"
    "warp"
  ];
}
