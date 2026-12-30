# The tests of ./library.nix, without which no system is built that has its programs. None of these waits for them.
{ lib, merkavah, ... }:
{
  system.checks = lib.catAttrs "checked" (import ./library.nix merkavah.lib.sessionPackages);
}
