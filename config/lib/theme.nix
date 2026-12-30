# The single source of colours and fonts, shared by the wrappers in apps/ and
# by the NixOS modules in nixos/. Colours are bare hex; lib/color.nix turns one
# into whatever syntax a config wants. Each font names the package it comes
# from, so nothing has to repeat the mapping.
#
# `colors` is the palette and `roles` is what the palette is *for*. Configs
# name a role, so a colour can be moved without touching them; the exceptions
# are the places where a specific colour is the point rather than a choice —
# the terminal's ANSI palette, and the green/yellow/red of a gauge.
{ pkgs, private }:
let
  # Bought, and so not in this repository. TrueType rather than CFF because Qt forces FreeType's stem darkening on
  # for CFF, which makes qutebrowser draw it bolder than everything else.
  tx-02-data-pkg = pkgs.runCommand "tx-02-data" { } ''
    mkdir -p $out/share/fonts/truetype
    for style in Regular Bold; do
      font=${private.assets}/TX-02-Data-$style.ttf
      # config/example hasn't the font, as it is bought
      [ -e "$font" ] || font=${pkgs.dejavu_fonts}/share/fonts/truetype/DejaVuSansMono$([ $style = Regular ] || echo -$style).ttf
      cp "$font" $out/share/fonts/truetype/TX-02-Data-$style.ttf
    done
  '';
  # nixpkgs' libre-franklin has only the static faces, none between 400 and 500
  libre-franklin-pkg =
    let
      variable =
        file: hash:
        pkgs.fetchurl {
          name = "${file}.ttf";
          url = "https://raw.githubusercontent.com/google/fonts/5026800714d07231937d92eb4cceabf06e05d74e/ofl/librefranklin/${file}%5Bwght%5D.ttf";
          inherit hash;
        };
      upright = variable "LibreFranklin" "sha256-IynzlLEO0ccRB98g/dwR4rsbaMHsuzhfl1s2/WSpcfg=";
      italic = variable "LibreFranklin-Italic" "sha256-uNL0AgO9TZD+PoBZU9m3nWKmSG23VtmEsNjvRDWzZ7o=";
      weights = [
        "Thin"
        "ExtraLight"
        "Light"
        "Regular"
        "Medium"
        "SemiBold"
        "Bold"
        "ExtraBold"
        "Black"
      ];
    in
    pkgs.runCommand "libre-franklin"
      {
        # `web` is what the sites serve at /fonts/, apart so that fontconfig doesn't find each face twice
        outputs = [
          "out"
          "web"
        ];
        nativeBuildInputs = [
          (pkgs.python3.withPackages (p: [
            p.fonttools
            p.brotli
            p.skia-pathops
          ]))
        ];
      }
      ''
        mkdir -p $out/share/fonts/truetype $web
        # face SOURCE NAME WEIGHT STYLE: as TrueType, and as WOFF2 with its rule in the stylesheet
        face() {
          to=$out/share/fonts/truetype/$2.ttf
          fonttools varLib.instancer -q $1 wght=$3 -o $to --remove-overlaps --update-name-table
          if [ $3 = 400 ]; then
            # cut at 450, with the name and the weight that programs ask for
            ttx -q -t name -o - $to > name.ttx
            fonttools varLib.instancer -q $1 wght=450 -o cut.ttf --remove-overlaps
            ttx -q -t OS/2 -o - cut.ttf | sed '/usWeightClass/s/450/400/' > weight.ttx
            ttx -q -f --no-recalc-timestamp -m cut.ttf -o weighed.ttf weight.ttx
            ttx -q -f --no-recalc-timestamp -m weighed.ttf -o $to name.ttx
          fi
          fonttools ttLib.woff2 compress -o $web/$2.woff2 $to
          echo "@font-face { font-family: \"Libre Franklin\"; font-weight: $3; font-style: $4; font-display: swap; src: url(\"$2.woff2\") format(\"woff2\"); }" >> $web/libre-franklin.css
        }
        ${pkgs.lib.concatStrings (
          pkgs.lib.imap1 (hundreds: name: ''
            face ${upright} LibreFranklin-${name} ${toString hundreds}00 normal
            face ${italic} LibreFranklinItalic-${pkgs.lib.removePrefix "Regular" name}Italic ${toString hundreds}00 italic
          '') weights
        )}
      '';
in
rec {
  colors = {
    black = "000000";
    red = "ff5544";
    green = "00dd66";
    yellow = "eedd33";
    blue = "77aaff";
    magenta = "bb99ff";
    cyan = "00bdbd";
    white = "ffffff";

    lightgrey = "bbbbbb";
    grey = "888888";
    darkgrey = "1a1a1a";
    darkishgrey = "444444";
  };

  roles = with colors; {
    foreground = white;
    background = black;
    # a surface sitting on the background: the bar, a selection, a filled cell
    surface = darkgrey;
    # a step up from `surface`: the row under the pointer, the rule between rows
    raised = darkishgrey;
    # text that is there to be skipped over: line numbers, punctuation
    dim = lightgrey;
    # the one colour that means "look here"
    accent = yellow;
    # "look here" for a second kind of thing that has to be told apart from it
    secondaryAccent = cyan;
    # values on the bar, which are read at a glance rather than looked for
    status = green;

    error = red;
    added = green;
    changed = magenta;
    removed = red;

    # syntax
    keyword = white;
    identifier = white;
    string = green;
    number = magenta;
    constant = cyan;
    special = blue;
    operator = lightgrey;
  };

  fonts = {
    serif = {
      family = "Libertinus Serif";
      package = pkgs.libertinus;
      fallbacks = [ "Noto Serif" ];
    };
    sansSerif = {
      family = "Libre Franklin";
      package = libre-franklin-pkg;
      fallbacks = [
        "Arial"
        "Noto Sans"
      ];
    };
    mono = {
      family = "TX-02-Data";
      # pt, which kitty and pango both take at 96dpi
      size = 10.5;
      package = tx-02-data-pkg;
      # the shader caption is shaped from the file itself, since there is no
      # family-name-to-file lookup on the Nix side
      file = "${tx-02-data-pkg}/share/fonts/truetype/TX-02-Data-Regular.ttf";
      fallbacks = [ "Noto Sans Mono" ];
    };
  };

  # faces we do not theme with but do need present: the fallbacks above name
  # Arial, the Notos and DejaVu Sans Mono (braille in the terminal), and emoji/CJK have to come from somewhere
  extraFontPackages = with pkgs; [
    corefonts
    noto-fonts
    noto-fonts-cjk-sans
    dejavu_fonts
    noto-fonts-color-emoji
  ];

  # requested family -> family to substitute. Remaps names we do not ship onto
  # ones we do: the classic sans requests onto the theme's sans, and the old
  # Linux Libertine / Biolinum names onto their Libertinus successors.
  familyAliases = {
    "Helvetica" = fonts.sansSerif.family;
    "Arial" = fonts.sansSerif.family;
    "Menlo" = fonts.mono.family;
    "Monaco" = fonts.mono.family;
    "Consolas" = fonts.mono.family;
    "Linux Libertine" = "Libertinus Serif";
    "Linux Libertine O" = "Libertinus Serif";
    "Linux Libertine G" = "Libertinus Serif";
    "Linux Libertine Display" = "Libertinus Serif Display";
    "Linux Libertine Display O" = "Libertinus Serif Display";
    "Linux Libertine Initials O" = "Libertinus Serif Initials";
    "Linux Libertine Mono" = "Libertinus Mono";
    "Linux Libertine Mono O" = "Libertinus Mono";
    "Linux Biolinum" = "Libertinus Sans";
    "Linux Biolinum O" = "Libertinus Sans";
    "Linux Biolinum G" = "Libertinus Sans";
    "Linux Biolinum Keyboard O" = "Libertinus Keyboard";
  };

  # requested family -> families to try, in order, for the characters it lacks.
  # The aliases above rewrite Arial onto the theme's sans, but they live in an
  # earlier conf.d file and have already run by the time these appends happen,
  # so the name here still reaches the real corefonts Arial.
  #
  # "Adwaita Sans"/"Adwaita Mono" are the libadwaita UI font names Firefox uses
  # for chrome (the URL bar, menus, …). We ship neither, so fontconfig resolves
  # the base text to the theme faces — but a glyph the base lacks (Greek λ in
  # the URL bar) came out in Libertinus Serif, because Firefox does *not* walk
  # fontconfig's fallback sort. It reads the families fontconfig appends to the
  # requested name — via its -moz-sentinel substitution — and treats those as
  # the font group, so an unshipped name with no append gets no fallback and
  # drops to Firefox's serif default. Giving these names the theme's chain
  # (primary first, so the base still lands on it) puts the fallback back in
  # reach; a plain alias would not, because Firefox needs the whole list.
  familyFallbacks = {
    "${fonts.serif.family}" = fonts.serif.fallbacks;
    "${fonts.sansSerif.family}" = fonts.sansSerif.fallbacks;
    "${fonts.mono.family}" = fonts.mono.fallbacks;
    "Adwaita Sans" = [ fonts.sansSerif.family ] ++ fonts.sansSerif.fallbacks;
    "Adwaita Mono" = [ fonts.mono.family ] ++ fonts.mono.fallbacks;
  };
}
