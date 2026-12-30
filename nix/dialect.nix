# The language of every Haskell file of this tree, and what every compilation gets: the one place that says it.
{
  language = "GHC2024";
  extensions = [
    "BlockArguments"
    "DerivingVia"
    "DuplicateRecordFields"
    "ImportQualifiedPost"
    "LexicalNegation"
    "MultiWayIf"
    "NamedFieldPuns"
    "NoFieldSelectors"
    "OverloadedRecordDot"
    "OverloadedStrings"
    "QuasiQuotes"
    "RecordWildCards"
    "TemplateHaskell"
  ];
  ghcOptions = [
    "-Wall"
    "-Werror"
  ];
}
