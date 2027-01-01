# Agents, their ledgers and all that they do.
pkgs:
let
  hearing = import ./nix/hearing.nix { inherit pkgs; };
  tools = import ./nix/tools.nix pkgs;
  # They wait more than they compute.
  TASTY_NUM_THREADS = 64;
  windows = {
    path = tools.all;
    environment = {
      inherit TASTY_NUM_THREADS;
      MERKAVAH_SCREEN_TOOLS = tools.screen;
      # Chromium aborts without a font, which a build's sandbox has none of
      FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.dejavu_fonts ]; };
      MERKAVAH_HEARING = hearing;
      MERKAVAH_TWO_VOICES = hearing.twoVoices;
    };
  };
in
{
  depends = [
    "Diff"
    "aeson"
    "async"
    "autodocodec"
    "autodocodec-openapi3"
    "bytestring"
    "cborg"
    "containers"
    "crypton"
    "dbus"
    "directory"
    "facetious"
    "file-embed"
    "filepath"
    "haskcord"
    "haskeline"
    "http-client"
    "http-client-tls"
    "http-types"
    "kushim"
    "mime-types"
    "network"
    "network-uri"
    "nisaba"
    "openapi3"
    "process"
    "ram"
    "regex-tdfa"
    "replumb-client"
    "serialise"
    "sqlite-simple"
    "stm"
    "temporary"
    "text"
    "time"
    "transformers"
    "typed-process"
    "unicode-transforms"
    "unix"
    "uuid"
    "wai"
    "warp"
  ];
  extensions = [
    "AllowAmbiguousTypes"
    "DeriveAnyClass"
  ];
  cSources = [ ./cbits/descriptor.c ];
  embedded."Merkavah.Viewing.PDF.Internal.Symbols" = [
    "src/Merkavah/Viewing/PDF/symbols.tsv ${./src/Merkavah/Viewing/PDF/symbols.tsv}"
  ];
  programs = {
    # A made-up ledger, for programs that show one.
    demo-ledger.directory = ./demo;
    # What agents see of the web and of programs with windows, in processes that can be walled off.
    merkavah-windows = {
      directory = ./windows;
      depends = [ "optparse-applicative" ];
    };
    # How many formulas of some PDFs come back the same, and the table that they are read by.
    pdf-measure.directory = ./measure;
  };
  tests = {
    beside = [ ./measure ];
    depends = [
      "QuickCheck"
      "tasty"
      "tasty-hunit"
      "tasty-quickcheck"
      "template-haskell"
    ];
    path = [ pkgs.ffmpeg-headless ];
    environment = { inherit TASTY_NUM_THREADS; };
    environments = {
      BrowserSpec = windows;
      ChromiumSpec = windows;
      PDFSpec = windows;
      # One opens `hk`.
      ScreenSpec = windows // {
        path = windows.path ++ [
          (import ../hekhal/outputs.nix {
            inherit pkgs;
            self = null;
          }).packages.x86_64-linux.hk
        ];
      };
      ViewingSpec = windows;
    };
  };
}
