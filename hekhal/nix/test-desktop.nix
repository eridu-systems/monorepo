# The programs that the tests of native windows run: a desktop with no screen, and a screen reader that prints what it is told, as text or as a `tree`, and clicks what has a name.
{ pkgs }:
let
  lib = pkgs.lib;
  sway = pkgs.writeText "sway-config" ''
    output HEADLESS-1 resolution 1280x800 position 0 0
    default_border none
    exec sh -c '"$HEKHAL_TEST_DESKTOP/run"; echo $? > "$HEKHAL_TEST_DESKTOP/status"; swaymsg exit'
  '';
  # Runs its arguments on the desktop. A bus of dbus-run-session's own configuration has two addresses, which AccessKit reads as one.
  desktop = pkgs.writeShellScriptBin "hekhal-test-desktop" ''
    export HEKHAL_TEST_DESKTOP=$(mktemp -d)
    trap 'rm -rf "$HEKHAL_TEST_DESKTOP"' EXIT
    { echo "#!${pkgs.runtimeShell}"; printf '%q ' "$@"; echo '>&3 2>&4'; } > "$HEKHAL_TEST_DESKTOP/run"
    chmod +x "$HEKHAL_TEST_DESKTOP/run"
    export PATH=$PATH:${
      lib.makeBinPath [
        pkgs.sway-unwrapped
        pkgs.glib
        pkgs.dbus
      ]
    }
    export XDG_RUNTIME_DIR=$HEKHAL_TEST_DESKTOP GSETTINGS_BACKEND=memory XDG_DATA_DIRS=${pkgs.at-spi2-core}/share
    export WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 WLR_RENDERER=pixman
    export SDL_VIDEO_DRIVER=wayland VK_DRIVER_FILES=${pkgs.mesa}/share/vulkan/icd.d/lvp_icd.x86_64.json LIBGL_ALWAYS_SOFTWARE=1 LIBGL_DRIVERS_PATH=${pkgs.mesa}/lib/dri GBM_BACKENDS_PATH=${pkgs.mesa}/lib/gbm
    export __EGL_VENDOR_LIBRARY_FILENAMES=${pkgs.mesa}/share/glvnd/egl_vendor.d/50_mesa.json
    dbus-run-session --config-file=${pkgs.dbus}/share/dbus-1/session.conf -- ${pkgs.runtimeShell} -c '
      export DBUS_SESSION_BUS_ADDRESS=''${DBUS_SESSION_BUS_ADDRESS%%;*}
      gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus --method org.freedesktop.DBus.Properties.Set org.a11y.Status IsEnabled "<true>" > /dev/null
      exec sway --config ${sway}' 3>&1 4>&2 > "$HEKHAL_TEST_DESKTOP/log" 2>&1
    test -e "$HEKHAL_TEST_DESKTOP/status" || cat "$HEKHAL_TEST_DESKTOP/log"
    exit "$(cat "$HEKHAL_TEST_DESKTOP/status" || echo 1)"
  '';
  reader =
    pkgs.writers.writePython3Bin "hekhal-test-reader"
      {
        libraries = [ pkgs.python3Packages.pygobject3 ];
        flakeIgnore = [
          "E402"
          "E501"
        ];
        makeWrapperArgs = [
          "--prefix"
          "GI_TYPELIB_PATH"
          ":"
          (lib.makeSearchPath "lib/girepository-1.0" [
            pkgs.at-spi2-core
            pkgs.glib.out
            pkgs.gobject-introspection-unwrapped
          ])
        ];
      }
      ''
        import sys
        import time
        import gi
        gi.require_version("Atspi", "2.0")
        from gi.repository import Atspi


        def say(node):
            text = node.get_text_iface()
            if text:
                print(repr(node.get_name()), repr(Atspi.Text.get_text(text, 0, Atspi.Text.get_character_count(text))), "caret", Atspi.Text.get_caret_offset(text))
            elif node.get_role_name() == "check box":
                print(repr(("☑ " if node.get_state_set().contains(Atspi.StateType.CHECKED) else "☐ ") + node.get_name()))
            elif node.get_role_name() in ["button", "push button", "link"]:
                print(repr(node.get_name()))
            for index in range(node.get_child_count()):
                say(node.get_child_at_index(index))


        def below(node):
            yield node
            for index in range(node.get_child_count()):
                yield from below(node.get_child_at_index(index))


        def first(wanted):
            # a window tells what it shows only once that is drawn
            for _ in range(600):
                for node in below(desktop):
                    if wanted(node):
                        return node
                time.sleep(0.1)
            sys.exit("there is no such thing")


        def tree(node, depth):
            print("  " * depth + node.get_role_name(), repr(node.get_name()))
            for index in range(node.get_child_count()):
                tree(node.get_child_at_index(index), depth + 1)


        Atspi.init()
        for _ in range(50):
            desktop = Atspi.get_desktop(0)
            if desktop.get_child_count():
                break
            time.sleep(0.1)
        if sys.argv[1:] == ["tree"]:
            tree(desktop, 0)
        elif sys.argv[1:2] == ["click"]:
            first(lambda node: node.get_action_iface() and node.get_name() == sys.argv[2]).get_action_iface().do_action(0)
        elif sys.argv[1:2] == ["fill"]:
            Atspi.EditableText.set_text_contents(first(lambda node: node.get_editable_text_iface()), sys.argv[2])
        else:
            say(desktop)
      '';
in
[
  desktop
  reader
  pkgs.grim
  pkgs.wl-clipboard
  pkgs.wtype
]
