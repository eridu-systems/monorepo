# The patched discord-haskell decodes a GUILD_CREATE with a GIF sticker and one of an unknown format, and logs little of a payload that it can't.
{ pkgs }:
let
  check = pkgs.writers.writeHaskellBin "check" {
    libraries = p: [
      (import ../nixos/scintilla/discord-haskell.nix { inherit pkgs; } p)
      p.aeson
      p.bytestring
      p.text
    ];
  } ./discord-haskell.hs;
in
pkgs.runCommand "discord-haskell" { } ''
  ${check}/bin/check ${./guild-create.json}
  touch $out
''
