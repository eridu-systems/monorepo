# RaTeX's C library, which lays out LaTeX's formulas, with KaTeX's fonts, under the SIL Open Font License, as another output. The patch makes a panic an error of the formula, not the end of the program, says a letter by its character in the font, has \mathbf and the like reach all that is in them, and spaces fractions as TeX does.
{ rustPlatform, fetchFromGitHub }:
rustPlatform.buildRustPackage {
  pname = "ratex";
  version = "0.1.16";
  src = fetchFromGitHub {
    owner = "erweixin";
    repo = "RaTeX";
    tag = "v0.1.16";
    hash = "sha256-iSN29xs40YwRKqIYzhW4VGHbp43Izri0L4qMxPjhtQk=";
  };
  cargoHash = "sha256-Od8mvBK7eeaar23xz5rdBkZEpYVNyJlLlAns1TuLhKM=";
  patches = [ ./ratex.patch ];
  cargoBuildFlags = [ "--package=ratex-ffi" ];
  cargoTestFlags = [
    "--package=ratex-ffi"
    "--package=ratex-layout"
  ];
  outputs = [
    "out"
    "fonts"
  ];
  postInstall = ''
    rm $out/lib/*.a
    install -Dm644 -t $out/include crates/ratex-ffi/include/ratex.h
    install -Dm644 -t $fonts fonts/*.ttf licenses/*
  '';
}
