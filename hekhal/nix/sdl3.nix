# SDL with what a window on Wayland or X11 uses, whichever there is: with all it can have, GTK is loaded into each window, and the C compiler's arguments are too long.
{
  lib,
  sdl3,
  dbus,
  libdecor,
  writeShellScriptBin,
}:
let
  # A title bar where the desktop draws none, as GNOME and WSL don't, in cairo rather than GTK.
  titleBars = (libdecor.override { gtk3 = null; }).overrideAttrs (old: {
    mesonFlags = old.mesonFlags ++ [ (lib.mesonEnable "gtk" false) ];
  });
in
(sdl3.override {
  alsaSupport = false;
  drmSupport = false;
  ibusSupport = false;
  jackSupport = false;
  libdecor = titleBars;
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
    postFixup = "patchelf --add-rpath ${lib.getLib dbus}/lib $lib/lib/libSDL3.so";
    passthru = old.passthru // {
      inherit titleBars;
    };
  })
