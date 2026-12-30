# Markdown, files by their hash, and how values show themselves.
_: {
  depends = [
    "aeson"
    "bytestring"
    "cborg"
    "commonmark"
    "commonmark-extensions"
    "containers"
    "crypton"
    "http-media"
    "parsec"
    "ram"
    "serialise"
    "text"
  ];
  tests.depends = [
    "QuickCheck"
    "tasty"
    "tasty-hunit"
    "tasty-quickcheck"
  ];
}
