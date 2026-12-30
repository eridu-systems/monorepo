# HarfBuzz with the GLib of ./glib.nix.
{ harfbuzz, callPackage }:
(harfbuzz.override {
  glib = callPackage ./glib.nix { };
  # gobject-introspection brings nixpkgs' GLib
  withIntrospection = false;
}).overrideAttrs
  { doCheck = false; }
