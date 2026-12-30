# A text file with the set's values where it says @NAME@.
values: file:
builtins.toFile (baseNameOf file) (
  builtins.replaceStrings (map (name: "@${name}@") (
    builtins.attrNames values
  )) (builtins.attrValues values) (builtins.readFile file)
)
