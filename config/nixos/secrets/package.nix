# The proxy.
_: {
  depends = [
    "aeson"
    "async"
    "base64-bytestring"
    "brotli"
    "bytestring"
    "case-insensitive"
    "containers"
    "crypton"
    "crypton-asn1-encoding"
    "crypton-asn1-types"
    "crypton-connection"
    "crypton-pem"
    "crypton-x509"
    "crypton-x509-store"
    "data-default"
    "directory"
    "http-client"
    "http-client-tls"
    "http-types"
    "network"
    "ram"
    "recv"
    "stm"
    "streaming-commons"
    "text"
    "time-hourglass"
    "tls"
    "unix"
    "wai"
    "wai-websockets"
    "warp"
    "websockets"
  ];
  extensions = [ "DeriveAnyClass" ];
  programs.secret = {
    depends = [
      "filepath"
      "optparse-applicative"
    ];
    # the heap is small, and collectors that wait for each other cost more than they save
    options = [
      "-threaded"
      "-with-rtsopts=-N4 -qg -A4m"
    ];
  };
  tests.depends = [
    "tasty"
    "tasty-hunit"
    "zlib"
  ];
}
