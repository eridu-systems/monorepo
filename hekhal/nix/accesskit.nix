# AccessKit's C library, which nixpkgs doesn't have.
{ rustPlatform, fetchFromGitHub }:
rustPlatform.buildRustPackage {
  pname = "accesskit-c";
  version = "0.24.0";
  src = fetchFromGitHub {
    owner = "AccessKit";
    repo = "accesskit-c";
    rev = "0.24.0";
    hash = "sha256-xGpvZ/KjQ+N8OciXluNNWGlFmtg1GYEmsaQrX5jcm98=";
  };
  cargoHash = "sha256-Gd3of5rAZxJjRgGhCNe+HKhRgJ5grOsQlr9d19Ryl+U=";
  postInstall = ''
    install -Dm644 include/accesskit.h $out/include/accesskit.h
    rm $out/lib/libaccesskit.a
  '';
}
