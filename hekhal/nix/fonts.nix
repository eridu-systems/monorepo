# The fonts of native windows ("Hekhal.Internal.Shape"), as files by style: a face for prose, which is Libre Franklin at a weight of 450 if none is given, that only its variable font has, a face for code, either without its thin cuts if it has none, a font of what checkboxes show, and a fallback, which has braille.
{
  lib,
  runCommand,
  fetchurl,
  python3,
  dejavu_fonts,
}:
let
  variable =
    name: hash:
    fetchurl {
      name = "${name}.ttf";
      url = "https://raw.githubusercontent.com/google/fonts/e2332cf862ac3145c0ee5f24f04f4c1819b2410b/ofl/librefranklin/${name}%5Bwght%5D.ttf";
      inherit hash;
    };
  upright = variable "LibreFranklin" "sha256-IynzlLEO0ccRB98g/dwR4rsbaMHsuzhfl1s2/WSpcfg=";
  italic = variable "LibreFranklin-Italic" "sha256-uNL0AgO9TZD+PoBZU9m3nWKmSG23VtmEsNjvRDWzZ7o=";
  cut =
    font: weight:
    runCommand "libre-franklin-${toString weight}.ttf"
      { nativeBuildInputs = [ python3.pkgs.fonttools ]; }
      ''
        fonttools varLib.instancer ${font} wght=${toString weight} -o $out
      '';
  # as fallbacks are taken in the order of their names, it comes before the other
  marks = runCommand "marks.ttf" {
    nativeBuildInputs = [ python3.pkgs.fonttools ];
  } "ttx -q --no-recalc-timestamp -o $out ${./marks.ttx}";
  named =
    face: files:
    lib.mapAttrs' (style: lib.nameValuePair "${face}-${style}.ttf") (
      {
        Thin = files.Regular;
        ThinItalic = files.Italic;
      }
      // files
    );
in
{
  prose ? {
    Thin = cut upright 100;
    Regular = cut upright 450;
    Bold = cut upright 700;
    ThinItalic = cut italic 100;
    Italic = cut italic 450;
    BoldItalic = cut italic 700;
  },
  code ?
    builtins.mapAttrs (_: style: "${dejavu_fonts}/share/fonts/truetype/DejaVuSansMono${style}.ttf")
      {
        Regular = "";
        Bold = "-Bold";
        Italic = "-Oblique";
        BoldItalic = "-BoldOblique";
      },
}:
runCommand "hekhal-fonts" { } (
  "mkdir $out\n"
  + lib.concatStrings (
    lib.mapAttrsToList (name: file: "test -f ${file}\nln -s ${file} $out/${name}\n") (
      named "Prose" prose
      // named "Code" code
      // {
        "Marks.ttf" = marks;
        "Symbols.ttf" = "${dejavu_fonts}/share/fonts/truetype/DejaVuSans.ttf";
      }
    )
  )
)
