# Every user-facing program, as one attrset. Entries can refer to each other as
# `apps.<name>` — that self-reference is how niri names the rest of the session
# by store path, and how alarm calls the wrapped mpv.
{
  pkgs,
  wrappers,
  merkavah,
  hekhal,
  replumb,
  ublock-origin-lite,
  env,
}:
let
  inherit (pkgs) lib;

  modules = [
    ./agents.nix
    ./browser.nix
    ./editor.nix
    ./feeds.nix
    ./hekhal.nix
    ./media.nix
    ./terminal.nix
    ./vcs.nix
    ./desktop/bar.nix
    ./desktop/lock.nix
    ./desktop/niri.nix
    ./desktop/notifications.nix
  ];

  args = {
    inherit
      pkgs
      lib
      wrappers
      merkavah
      hekhal
      replumb
      ublock-origin-lite
      ;
  }
  // env;
in
lib.fix (apps: lib.foldl' (acc: m: acc // import m (args // { inherit apps; })) { } modules)
