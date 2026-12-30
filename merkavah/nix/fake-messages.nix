# A program of the checks that have a model of their own, which `FakeMessages` serves.
pkgs: name: main:
import ../../nix/program.nix pkgs name {
  inherit main;
  modules = [ ./FakeMessages.hs ];
  libraries = p: [
    p.aeson
    p.async
    p.http-types
    p.wai
    p.warp
  ];
}
