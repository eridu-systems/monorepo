# A user whom root trusts with nothing runs `curl URL | sh` on NixOS, whose Nix has no part in it: they have an agent that they talk to, that acts, that doesn't see their files, and that is there after a reboot.
{
  testers,
  pkgs,
  site,
}:
let
  programs = import ./stranger-test pkgs;
in
testers.runNixOSTest {
  name = "merkavah-stranger";
  defaults = ../../nix/vm-store.nix;
  nodes.machine = {
    users.users.ada = {
      isNormalUser = true;
      uid = 1000;
    };
    environment.systemPackages = [ programs.dialogue ];
    # lets a user have their services start with the machine
    security.polkit.enable = true;
    services.nginx.enable = true;
    services.nginx.virtualHosts.localhost.root = site "http://localhost";
    systemd.services.api = {
      wantedBy = [ "multi-user.target" ];
      serviceConfig.ExecStart = "${pkgs.lib.getExe programs.api}";
    };
    virtualisation = {
      # nothing of merkavah is in the store but the files that nginx serves
      mountHostNixStore = false;
      useNixStoreImage = true;
      memorySize = 2048;
      diskSize = 6000;
      cores = 2;
    };
  };
  testScript = ''
    import shlex

    def ada(command):
        return machine.succeed(f"su -l ada -c {shlex.quote('export XDG_RUNTIME_DIR=/run/user/1000 PATH=~/.local/bin:$PATH; ' + command)}")

    def dialogue(command, *script):
        shown = ada("dialogue " + " ".join(map(shlex.quote, [command, *script])))
        print(shown)
        return shown

    machine.wait_for_unit("nginx.service")
    machine.wait_for_unit("api.service")
    # as a login would
    machine.succeed("systemctl start user@1000.service")
    ada("echo 'where the treasure is' > ~/secret")

    other = ["Numbers", "4", "Where is it?", "http://127.0.0.1:8518/v1", "Which model of theirs?", "repeater", "Your key"]

    # but for the session's process, which waits ten minutes for who may come back
    def nothing_runs():
        machine.wait_until_fails("pgrep -u ada -l 'agents|merkavah'", timeout=60)

    with subtest("one command, a provider and its key, and the agent answers"):
        shown = dialogue("curl -fsSL http://localhost/install | sh", *other, "wrong", "Your key", "the-key", "Say what you want done", "Good evening.", "I heard this")
        assert "The key isn't accepted: No such key." in shown
        nothing_runs()

    with subtest("each `merkavah` begins anew, in its directory"):
        ada("mkdir ~/work")
        shown = dialogue("cd ~/work; merkavah", "> ", 'look: [sh|pwd; cat ~/secret; merkavah check|]', "It compiles.")
        assert "/home/ada/work" in shown and "treasure" in shown and "Good evening." not in shown
        nothing_runs()
        assert "Good evening." in dialogue("merkavah --continue", "> ", "Still there?", "I heard this")

    with subtest("a program that doesn't compile says so"):
        ada("cp ~/.config/merkavah/main.hs main.hs; echo nonsense >> ~/.config/merkavah/main.hs")
        machine.fail("su -l ada -c '~/.local/bin/merkavah check'")
        ada("cp main.hs ~/.config/merkavah/main.hs; merkavah check")

    with subtest("the key is nobody else's, and in no repository"):
        ada("test $(stat -c %a ~/.local/share/merkavah/api-key) = 600; ! git -C ~/.config/merkavah grep the-key")

    with subtest("there is no service, and nothing of theirs is outside of their home"):
        machine.fail("su -l ada -c 'XDG_RUNTIME_DIR=/run/user/1000 systemctl --user cat merkavah'")
        # but for the VM's own, and the empty directories that GHC leaves
        outside = machine.succeed("find / -xdev -user ada -not -path '/home/ada*' -not -path '/proc/*' -not -path '/tmp/shared' -not -path '/tmp/xchg' -not \\( -path '/tmp/ghc*_tmp_*' -empty \\)")
        assert outside == "", outside

    with subtest("where no window can open, all goes on in the terminal"):
        shown = ada("WAYLAND_DISPLAY=nowhere merkavah init < /dev/null")
        assert "The window couldn't open" in shown and "This version is the one in use now." in shown and "Graphics drivers" not in shown
  '';
}
