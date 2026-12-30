# build-hook.hs as a program.
pkgs:
import ../../nix/program.nix pkgs "build-hook" {
  main = ./build-hook.hs;
  libraries = p: [
    p.aeson
    p.async
    p.network
  ];
}
