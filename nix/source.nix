# What the package in the directory is built from: without its tests and texts, so that a change in these builds nothing that depends on it.
lib: name: root:
lib.fileset.toSource {
  inherit root;
  fileset = lib.fileset.unions (
    [ (root + "/${name}.cabal") ]
    ++ map (directory: lib.fileset.maybeMissing (root + "/${directory}")) [
      "android"
      "app"
      "app-client"
      "cbits"
      "desktop"
      "shaders"
      "src"
    ]
  );
}
