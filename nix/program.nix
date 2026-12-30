# A small program of ours, `bin/NAME`: `program "goats" { main = ./goats.hs; }`, with the `modules` beside it that it imports, and the `libraries` that GHC doesn't bring.
pkgs:
let
  dialect = import ./dialect.nix;
in
name:
{
  main,
  modules ? [ ],
  libraries ? _: [ ],
}:
pkgs.writers.writeHaskellBin name {
  inherit libraries;
  ghcArgs = [
    "-O"
    "-threaded"
    "-outputdir"
    "objects"
    "-i${
      pkgs.linkFarm "${name}-modules" (
        map (path: {
          name = baseNameOf path;
          inherit path;
        }) modules
      )
    }"
    "-X${dialect.language}"
  ]
  ++ map (extension: "-X${extension}") dialect.extensions
  ++ dialect.ghcOptions
  ++ [
    "-optl-fuse-ld=mold"
    "-optl-B${pkgs.mold}/bin"
  ];
} main
