# SDL with what a window on Wayland or X11 uses, whichever there is: with all it can have, GTK is loaded into each window, and the C compiler's arguments are too long.
{
  lib,
  sdl3,
  dbus,
  libdecor,
  libxkbcommon,
  xkeyboard_config,
  cairo,
  pango,
  callPackage,
  writeShellScriptBin,
}:
let
  # systemd would come with it, only to start a bus that isn't there
  bus = dbus.override { enableSystemd = false; };
  glib = callPackage ./glib.nix { };
  smallCairo = cairo.override { inherit glib; };
  # A title bar where the desktop draws none, as GNOME and WSL don't, in cairo rather than GTK.
  titleBars =
    (libdecor.override {
      dbus = bus;
      gtk3 = null;
      cairo = smallCairo;
      pango = pango.override {
        inherit glib;
        cairo = smallCairo;
        harfbuzz = callPackage ./harfbuzz.nix { };
        withIntrospection = false;
      };
    }).overrideAttrs
      (old: {
        mesonFlags = old.mesonFlags ++ [ (lib.mesonEnable "gtk" false) ];
      });
in
(sdl3.override {
  alsaSupport = false;
  dbus = bus;
  drmSupport = false;
  ibusSupport = false;
  jackSupport = false;
  libdecor = titleBars;
  libxkbcommon = libxkbcommon.override {
    # without the translated names of keyboard layouts
    xkeyboard_config = xkeyboard_config.overrideAttrs (old: {
      postInstall = old.postInstall + "rm -r $out/share/locale";
    });
  };
  libusbSupport = false;
  pipewireSupport = false;
  pulseaudioSupport = false;
  sndioSupport = false;
  traySupport = false;
  # for its dialogs, which hekhal has none of
  zenity = writeShellScriptBin "zenity" "exit 1";
}).overrideAttrs
  (old: {
    # they start the subsystems that are left out
    doCheck = false;
    # it opens the library by its name, for whether the desktop is dark
    postFixup = "patchelf --add-rpath ${lib.getLib bus}/lib $lib/lib/libSDL3.so";
    passthru = old.passthru // {
      inherit titleBars;
    };
  })
