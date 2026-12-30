# What an agent's Haskell file is compiled with, beside what it says itself.
map (option: "-X${option}") [
  "GHC2024"
  "BlockArguments"
  "DuplicateRecordFields"
  "NamedFieldPuns"
  "NoFieldSelectors"
  "OverloadedRecordDot"
  "OverloadedStrings"
]
++ [
  "-Wall"
  "-threaded"
]
