# Colours in theme.nix are bare "rrggbb"; each config wants them in its own
# syntax, so the conversions live here rather than at every call site.
{ lib }:
let
  digits = lib.listToAttrs (
    lib.imap0 (i: d: lib.nameValuePair d i) (lib.stringToCharacters "0123456789abcdef")
  );
  nibble = c: digits.${lib.toLower c};
  byteAt = c: i: 16 * nibble (builtins.substring i 1 c) + nibble (builtins.substring (i + 1) 1 c);
in
rec {
  # "#rrggbb", for everything that speaks CSS-ish colours
  hash = c: "#${c}";
  hashAll = lib.mapAttrs (_: hash);

  # decimal components
  rgb = c: {
    r = byteAt c 0;
    g = byteAt c 2;
    b = byteAt c 4;
  };

  glsl =
    c:
    "vec3(0x${builtins.substring 0 2 c}, 0x${builtins.substring 2 2 c}, 0x${builtins.substring 4 2 c}) / 255.0";

  # a truecolour SGR sequence, ready to be pasted into a bash $'...' literal
  ansiFg =
    c:
    let
      v = rgb c;
    in
    "\\033[38;2;${toString v.r};${toString v.g};${toString v.b}m";
  ansiReset = "\\033[0m";
}
