# Merkavah for a machine without Nix, as a directory that runs anywhere (./bundle.nix): `bin/merkavah`, with the GHC that compiles their agents and the sessions these run code in.
# `haskellPackages` are of ../../nix/interpreter.nix. `app` is the programs, and `hekhal` the directory of what a window takes.
{
  lib,
  callPackage,
  dbus,
  gitMinimal,
  glib,
  glibcLocales,
  libx11,
  mupdf-headless,
  ripgrep,
  runCommand,
  util-linux,
  vulkan-loader,
  writeText,
}:
{
  haskellPackages,
  app,
  hekhal,
  fonts,
}:
let
  inherit (haskellPackages) ghc;
  units =
    # what an agent's sessions and its main.hs import, and what comes with GHC, but for Cabal and haddock
    [
      "replumb"
      "merkavah-here"
      "aeson"
    ]
    ++ [
      "array"
      "base"
      "binary"
      "bytestring"
      "containers"
      "deepseq"
      "directory"
      "exceptions"
      "filepath"
      "mtl"
      "parsec"
      "pretty"
      "process"
      "stm"
      "template-haskell"
      "text"
      "time"
      "transformers"
      "unix"
    ];
  main = callPackage ./main.nix { } ghc;
  # It finds its other programs from where it is, and has /bin/sh run what is the shell's. It speaks English, and neither serves nor sends mail.
  git = (gitMinimal.override { nlsSupport = false; }).overrideAttrs (old: {
    makeFlags = old.makeFlags ++ [
      "RUNTIME_PREFIX=1"
      # from there, where configure has the whole paths
      "gitexecdir=libexec/git-core"
      "template_dir=share/git-core/templates"
      "SHELL_PATH=/bin/sh"
    ];
    # else the scripts name the store's shell, sed and grep
    dontPatchShebangs = true;
    postInstall = "";
    postFixup = "";
    doInstallCheck = false;
    disallowedReferences = [ ];
    outputs = [ "out" ];
  });
  locales = glibcLocales.override {
    allLocales = false;
    locales = [ "C.UTF-8/UTF-8" ];
  };
  drivers = callPackage (hekhal + "/nix/drivers.nix") { };
  inherit (callPackage (hekhal + "/nix/sdl3.nix") { }) titleBars;
  slimGlib = lib.getLib (
    glib.overrideAttrs (old: {
      mesonFlags = old.mesonFlags ++ [
        "-Dselinux=disabled"
        "-Dlibmount=disabled"
      ];
      doCheck = false;
    })
  );
  # git's other programs, without those that serve, send mail or work with other systems for versions
  gitCore = runCommand "git-core" { } ''
    cp -r ${git}/libexec/git-core $out
    chmod -R u+w $out
    cd $out
    rm -rf git-{shell,daemon,http-backend,http-push,http-fetch,imap-send,cvs*,svn,p4,archimport,instaweb,gui*,citool,send-email} scalar
    ln -sf ../../bin/git git
    # as git has it, before nixpkgs named its own gettext there
    sed -i '/export PATH=/d; s|/nix/store/[^ "]*/bin/||; s|/nix/store/[^"]*|/usr/share/locale|' git-sh-i18n
  '';
  # with %S for where it all is, which is told
  locale = runCommand "locale" { } ''
    cp -r --no-preserve=mode ${libx11}/share/X11/locale $out
    grep -rlZ ${libx11} $out | xargs -0 sed -i 's|${libx11}/share/X11/locale|%S|'
  '';
  # each is found from the file that describes it
  windowDrivers = runCommand "window-drivers" { } ''
    mkdir -p $out/icd.d
    ln -s ${drivers}/lib/libvulkan_*.so $out/
    for file in ${drivers}/share/vulkan/icd.d/*; do
      sed 's|"library_path": *".*/|"library_path": "../|' $file > $out/icd.d/$(basename $file)
    done
  '';
in
callPackage ./bundle.nix { } {
  name = "merkavah";
  inherit ghc units;
  ghcWithPackages = haskellPackages.ghcWithPackages (
    packages:
    map (name: packages.${name}) [
      "replumb"
      "merkavah-here"
      "aeson"
    ]
  );
  files = {
    "programs/merkavah" = "${app}/bin/merkavah";
    "programs/merkavah-window.bin" = "${app}/bin/merkavah-window";
    "programs/replumb.bin" = lib.getExe haskellPackages.replumb-daemon.programs.replumb;
    "programs/main.o" = main;
    "lib/locale-archive" = "${locales}/lib/locale/locale-archive";
    # what agents have beside the system's own programs, and replumb by its name
    "tools/bin/git" = "${git}/bin/git";
    "tools/bin/rg" = lib.getExe ripgrep;
    # reads PDFs
    "tools/bin/mutool" = lib.getExe' mupdf-headless "mutool";
    "tools/bin/setsid" = "${util-linux}/bin/setsid";
    "tools/bin/prlimit" = "${util-linux}/bin/prlimit";
    "tools/libexec/git-core" = gitCore;
    "tools/share/git-core/templates" = "${git}/share/git-core/templates";
    "window/fonts" = fonts;
    "window/fonts.conf" = writeText "fonts.conf" ''
      <fontconfig><dir prefix="relative">fonts</dir><cachedir prefix="xdg">fontconfig</cachedir></fontconfig>
    '';
    "window/drivers" = windowDrivers;
    "window/decorations" = "${titleBars}/lib/libdecor/plugins-1";
    # how two keys make a letter
    "window/locale" = locale;
  };
  libraries = {
    "libvulkan.so.1" = "${lib.getLib vulkan-loader}/lib/libvulkan.so.1";
    # without systemd's and mount's, which nothing here asks them for
    "libdbus-1.so.3" = "${lib.getLib (dbus.override { enableSystemd = false; })}/lib/libdbus-1.so.3";
  }
  // lib.genAttrs [
    "libglib-2.0.so.0"
    "libgio-2.0.so.0"
    "libgobject-2.0.so.0"
    "libgmodule-2.0.so.0"
  ] (name: "${slimGlib}/lib/${name}");
  # for debugging information from the net, OpenGL and names in other alphabets
  without = [
    "libdebuginfod.so.1"
    "libGL.so.1"
    "libGLESv1_CM.so.1"
    "libGLESv2.so.2"
    "libOpenGL.so.0"
    "libidn2.so.0"
  ];
  scripts = {
    "bin/merkavah" = ''
      # by the link to the version in use, if this is under one, as what is written down lasts longer than a version
      export MERKAVAH_PROGRAM="''${here%/*}/current/bin/merkavah"
      [ -e "$MERKAVAH_PROGRAM" ] || MERKAVAH_PROGRAM="$here/bin/merkavah"
      export MERKAVAH_FETCH="$here/programs/fetch" MERKAVAH_GHC="$here/programs/compile" MERKAVAH_WINDOW="$here/programs/merkavah-window" MERKAVAH_SESSION="$here/programs/replumb"
      export PATH="''${MERKAVAH_PROGRAM%/*}:$PATH:$here/tools/bin"
      # text is UTF-8, in a locale that comes along, as our C library may not read the system's. That variable is only ours, and the language stays.
      [ -z "$LC_ALL" ] || export LANG="$LC_ALL"
      unset LC_ALL
      # which our programs would take for theirs, and stop
      unset GHCRTS
      export LC_CTYPE=C.UTF-8 LOCALE_ARCHIVE_2_27="$here/lib/locale-archive"
      # what our C library and ncurses would look for in the store
      export TZDIR="''${TZDIR:-/usr/share/zoneinfo}"
      export TERMINFO_DIRS="''${TERMINFO_DIRS:-/etc/terminfo:/lib/terminfo:/usr/share/terminfo}"
      exec "$here/programs/merkavah" "$@"
    '';
    # not with the packages of a project that they work on, which `stack exec` and cabal name in these and in files
    "programs/compile" = ''
      unset GHC_PACKAGE_PATH GHC_ENVIRONMENT
      exec "$here/ghc/bin/ghc" -package-env=- -dynamic -no-hs-main "$here/programs/main.o" ${toString (import ./ghc-options.nix)} "$@"
    '';
    "programs/replumb" = ''
      export REPLUMB_PROGRAM="$here/programs/replumb" REPLUMB_TOOLS="$here/tools/bin" LANG="''${LANG:-C.UTF-8}"
      export NIX_GHC="$here/ghc/bin/ghc" NIX_GHC_LIBDIR="$here/ghc/lib" GHC_PACKAGE_PATH="$here/ghc/lib/package.conf.d" GHC_ENVIRONMENT=-
      export REPLUMB_COMMAND_WITHOUT=GHC_PACKAGE_PATH:GHC_ENVIRONMENT:NIX_GHC:NIX_GHC_LIBDIR:REPLUMB_TOOLS:REPLUMB_COMMAND_WITHOUT
      exec "$here/programs/replumb.bin" "$@"
    '';
    "programs/merkavah-window" = ''
      ${import (hekhal + "/nix/window-environment.nix") {
        fonts = "$here/window/fonts";
        fontconfig = "$here/window/fonts.conf";
      }}
      # ours come only where the system's don't do
      [ ! -e "$here/pieces/drivers" ] || export VK_ADD_DRIVER_FILES="$here/window/drivers/icd.d"
      # where WSL has what its graphics driver loads
      [ ! -e /dev/dxg ] || export LD_LIBRARY_PATH="/usr/lib/wsl/lib''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
      export SDL_VULKAN_LIBRARY="$here/lib/libvulkan.so.1" SDL_X11_XCB_LIBRARY="$here/lib/libX11-xcb.so.1"
      export LIBDECOR_PLUGIN_DIR="$here/window/decorations" XLOCALEDIR="''${XLOCALEDIR:-$here/window/locale}"
      # its name for the desktop, by which it finds the entry in its menu
      export SDL_APP_ID=merkavah
      exec "$here/programs/merkavah-window.bin" "$@"
    '';
  };
}
