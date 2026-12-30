# Structured text and queries of it.
_: {
  depends = [
    "aeson"
    "bytestring"
    "conduit"
    "containers"
    "libyaml"
    "parsec"
    "scientific"
    "tagsoup"
    "text"
    "toml-parser"
    "transformers"
  ];
  tests.depends = [
    "tasty"
    "tasty-hunit"
  ];
}
