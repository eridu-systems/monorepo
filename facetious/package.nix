# Encrypted connections between programs, on one machine or several.
_: {
  depends = [
    "aeson"
    "bytestring"
    "containers"
    "crypton"
    "directory"
    "filepath"
    "mlkem"
    "network"
    "ram"
    "serialise"
    "text"
    "transformers"
    "unix"
  ];
  tests.depends = [
    "async"
    "tasty"
    "tasty-hunit"
    "temporary"
  ];
}
