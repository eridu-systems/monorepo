# format COMMIT: formats the Haskell and Nix that changed since the commit, in the top directory of a tree.
# fourmolu.yaml can't set extensions, and a file outside a package needs them.
# A file written by hand stays as it is, and a demo's *.rc.hs holds an image, a pixel a line once formatted.
extensions=(BlockArguments DerivingVia DuplicateRecordFields ImportQualifiedPost LexicalNegation MultiWayIf NamedFieldPuns NoFieldSelectors OverloadedRecordDot OverloadedStrings QuasiQuotes RecordWildCards TemplateHaskell)
since=$1
files() { git diff -z --name-only --diff-filter=d "$since" -- "$@"; }
files '*.hs' ':!*.rc.hs' ':!config/apps/hekhal/Haskshell.hs' | xargs -0r fourmolu --quiet --mode inplace "${extensions[@]/#/--ghc-opt=-X}"
files '*.nix' | xargs -0r nixfmt --quiet
