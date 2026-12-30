# discord-haskell that decodes stickers of any format, and logs only the start of a payload that it can't decode
{ pkgs }: p: pkgs.haskell.lib.appendPatch p.discord-haskell ./discord-haskell.patch
