# RaTeX's C library for Android, static, by the Rust project's own compiler, as only that takes its standard library for Android: nixpkgs would build both.
{
  callPackage,
  stdenv,
  fetchzip,
  rust,
  rustPlatform,
  cargo,
}:
let
  ratex = callPackage ../nix/ratex.nix { };
  inherit (rust.packages.prebuilt) rustc;
in
stdenv.mkDerivation {
  pname = "ratex-android";
  inherit (ratex)
    version
    src
    patches
    cargoDeps
    ;
  nativeBuildInputs = [
    rustPlatform.cargoSetupHook
    cargo
    rustc
  ];
  standardLibrary = fetchzip {
    url = "https://static.rust-lang.org/dist/rust-std-${rustc.version}-aarch64-linux-android.tar.xz";
    hash = "sha256-uJJ1QBOcCxSWCPRQV8AD8reOrq52z7iUXmp71ms+MOA=";
  };
  buildPhase = ''
    export RUSTFLAGS="--sysroot $standardLibrary/rust-std-aarch64-linux-android"
    cargo rustc --release --offline --package ratex-ffi --target aarch64-linux-android --crate-type staticlib
  '';
  installPhase = ''
    install -Dm644 -t $out/lib target/aarch64-linux-android/release/libratex_ffi.a
    install -Dm644 -t $out/include crates/ratex-ffi/include/ratex.h
  '';
  dontFixup = true;
}
