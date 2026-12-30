# Programs that agents use, and what the tests make and check things with.
pkgs:
let
  # It finds no fonts by itself, and falls back to those named.
  resvg =
    pkgs.runCommand "resvg"
      {
        nativeBuildInputs = [ pkgs.makeWrapper ];
        meta.mainProgram = "resvg";
      }
      ''
        makeWrapper ${pkgs.lib.getExe pkgs.resvg} $out/bin/resvg --add-flags '--skip-system-fonts --use-fonts-dir ${pkgs.dejavu_fonts}/share/fonts --font-family "DejaVu Sans" --sans-serif-family "DejaVu Sans" --serif-family "DejaVu Serif" --monospace-family "DejaVu Sans Mono"'
      '';
  # what the tests of PDFs make their documents with, and check formulas by
  tex = pkgs.texliveSmall.withPackages (p: [
    p.cm-super
    p.doublestroke
    p.fontaxes
    p.lm
    p.mathabx
    p.mathabx-type1
    p.mathtools
    p.mweights
    p.newtx
    p.rsfs
    p.stmaryrd
    p.tex-gyre
    p.xkeyval
    p.xstring
  ]);
in
{
  # What a hidden screen is made of.
  screen = pkgs.symlinkJoin {
    name = "merkavah-screen-tools";
    paths = [
      pkgs.sway
      pkgs.grim
      pkgs.dbus
      pkgs.at-spi2-core
    ];
  };
  all = [
    pkgs.bubblewrap
    pkgs.chromium
    pkgs.dash
    pkgs.ffmpeg-headless
    pkgs.git
    pkgs.jq
    pkgs.mupdf-headless
    pkgs.ripgrep
    pkgs.socat
    pkgs.util-linux
    resvg
    tex
    # what the tests of the hidden screen open: a GTK 3 program and a GTK 4 one
    pkgs.mousepad
    pkgs.zenity
  ];
}
