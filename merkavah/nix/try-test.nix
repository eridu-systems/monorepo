# Who has a merkavah already tries another (./try.nix) on sway, by the real keyboard and screen of the VM, and has theirs as it was afterwards.
{
  testers,
  pkgs,
  desktop,
  foot,
  merkavah-try,
}:
let
  programs = import ./stranger-test pkgs;
in
testers.runNixOSTest {
  name = "merkavah-try";
  defaults = ../../nix/vm-store.nix;
  nodes.machine = {
    users.users.ada = {
      isNormalUser = true;
      uid = 1000;
    };
    environment.systemPackages = [
      foot
      merkavah-try
    ]
    ++ desktop;
    programs.sway.enable = true;
    services.greetd = {
      enable = true;
      settings.default_session = {
        user = "ada";
        # niri draws on no processor
        command = "env WLR_RENDERER=pixman WLR_NO_HARDWARE_CURSORS=1 sway";
      };
    };
    environment.etc."sway/config".text = ''
      default_border none
      workspace_layout tabbed
      bindsym Mod4+t exec foot
      exec systemctl --user import-environment WAYLAND_DISPLAY
    '';
    systemd.services.api = {
      wantedBy = [ "multi-user.target" ];
      serviceConfig.ExecStart = "${pkgs.lib.getExe programs.api}";
    };
    virtualisation = {
      mountHostNixStore = false;
      useNixStoreImage = true;
      memorySize = 6144;
      diskSize = 10000;
      cores = 6;
      qemu.options = [ "-vga none -device virtio-vga,xres=1280,yres=800" ];
    };
  };
  testScript = ''
    import shlex

    bus = "/run/user/1000/reader/bus"

    def by_ada(command):
        return f"su -l ada -c {shlex.quote('export XDG_RUNTIME_DIR=/run/user/1000; ' + command)}"

    def ada(command):
        return machine.succeed(by_ada(command))

    def wait_for_words(words, timeout):
        machine.wait_until_succeeds(by_ada(f"DBUS_SESSION_BUS_ADDRESS=unix:path={bus} hekhal-test-reader | sed 's/\\\\n/ /g' | grep -F {shlex.quote(words)}"), timeout=timeout)

    def step(name, text, keys="", enter=True):
        wait_for_words(text, timeout=300)
        machine.sleep(1)
        machine.screenshot(name)
        machine.send_chars(keys)
        if enter:
            machine.send_key("ret")

    machine.wait_for_unit("greetd.service")
    machine.wait_for_file("/run/user/1000/wayland-1")
    ada("mkdir -p ~/.config/merkavah ~/.config/systemd/user; echo mine > ~/.config/merkavah/main.hs")
    ada("printf '[Service]\\nExecStart=/bin/sh -c \"exec sleep infinity\"\\n' > ~/.config/systemd/user/merkavah.service; systemctl --user daemon-reload; systemctl --user start merkavah")
    before = ada("systemctl --user show --property=MainPID merkavah; find ~/.config ~/.local -type f | sort | xargs md5sum")

    # the trial can't reach the desktop's bus, so its window tells what it says on one that is linked into the trial's directory
    ada("mkdir /run/user/1000/reader")
    ada(f"XDG_RUNTIME_DIR=/run/user/1000/reader GSETTINGS_BACKEND=memory XDG_DATA_DIRS=${pkgs.at-spi2-core}/share dbus-daemon --config-file=${pkgs.dbus}/share/dbus-1/session.conf --address=unix:path={bus} --fork > /dev/null 2>&1")
    ada(f"busctl --address=unix:path={bus} set-property org.a11y.Bus /org/a11y/bus org.a11y.Status IsEnabled b true")
    ada(f"until ln -s {bus} /run/user/1000/merkavah-try/bus; do sleep 0.01; done > /dev/null 2>&1 &")

    machine.sleep(5)
    machine.send_key("meta_l-t")
    machine.sleep(3)
    machine.send_chars("ANTHROPIC_API_KEY=of-another merkavah-try\n")
    # another provider, and not the one whose key is there
    step("01-providers", "get models from", enter=False)
    for key in [*["up"] * 2, "ret", *["up"] * 3, "ret", *["down"] * 5, "ret"]:
        machine.send_key(key)
        machine.sleep(1)
    step("03-address", "often ends in", "http://127.0.0.1:8518/v1")
    step("04-model-there", "model of theirs", "repeater")
    step("06-key", "Your key", enter=False)
    ada("printf the-key | WAYLAND_DISPLAY=wayland-1 wl-copy > /dev/null 2>&1")
    machine.send_key("ctrl-v")
    machine.sleep(1)
    machine.screenshot("07-pasted")
    machine.send_key("ret")
    machine.sleep(2)
    machine.screenshot("08-compiling")
    step("09-there", "works with you in the directory")
    machine.sleep(3)
    machine.send_chars("Good evening.\n")
    wait_for_words("heard this", timeout=120)
    machine.screenshot("10-conversation")

    with subtest("a key that is let through is in no log"):
        machine.fail("journalctl | grep of-another")

    with subtest("what they have is as it was, during the trial and after it"):
        ours = "systemctl --user show --property=MainPID merkavah; find ~/.config ~/.local -type f | sort | xargs md5sum"
        assert ada(ours) == before, ada(ours)
        # a window that is hidden while it still draws may not end when it is told to
        machine.sleep(3)
        machine.send_key("meta_l-t")
        machine.succeed("pkill -INT -u ada -x merkavah-try")
        machine.wait_until_fails("test -e /home/ada/.cache/merkavah-try -o -e /run/user/1000/merkavah-try", timeout=60)
        machine.wait_until_fails("pgrep -u ada 'agents|merkavah'", timeout=60)
        assert ada(ours) == before, ada(ours)
  '';
}
