# What ./stranger-test.nix does, for who has a desktop: one command, and all else happens in the window that it opens.
{
  testers,
  pkgs,
  desktop,
  site,
}:
let
  programs = import ./stranger-test pkgs;
in
testers.runNixOSTest {
  name = "merkavah-stranger-window";
  defaults = ../../nix/vm-store.nix;
  nodes.machine = {
    users.users.ada = {
      isNormalUser = true;
      uid = 1000;
    };
    environment.systemPackages = [ programs.window ] ++ desktop;
    # as any desktop has it
    hardware.graphics.enable = true;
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
      memorySize = 4096;
      diskSize = 8000;
      cores = 4;
    };
  };
  testScript = ''
    import shlex

    # as the reader says that there is an empty text to edit, and the cursor is in it
    writing = "''' ''' caret 0"

    def ada(command):
        return machine.succeed(f"su -l ada -c {shlex.quote('export XDG_RUNTIME_DIR=/run/user/1000 PATH=~/.local/bin:$PATH; ' + command)}")

    def window(pictures, command, *script):
        try:
            shown = ada(f"hekhal-test-desktop window /tmp/pictures/{pictures} " + " ".join(map(shlex.quote, [command, *script])))
            print(shown)
            return shown
        finally:
            machine.copy_from_machine(f"/tmp/pictures/{pictures}")

    machine.wait_for_unit("nginx.service")
    machine.wait_for_unit("api.service")
    machine.succeed("systemctl start user@1000.service")
    ada("echo 'where the treasure is' > ~/secret")

    with subtest("one command, and the window asks for the rest and becomes the conversation"):
        shown = window(
            "install",
            "curl -fsSL http://localhost/install | sh",
            "Where do you want to get models from", "<Return><Down><Down><Down><Return>",
            "☑ Another", "<Down><Down><Return>",
            "Where is it", "http://127.0.0.1:8518/v1<Return>",
            "Which model of theirs", "repeater<Return>",
            "Your key for repeater", "paste:wrong",
            "•••••", "<Return>",
            "The key isn't accepted", "paste:the-key",
            "•••••••", "<Return>",
            "All is there", "<Return>",
            writing, "Good evening.<Return>",
            "I heard this",
        )
        assert "This terminal isn't needed any more" in shown

    with subtest("when the window is closed, the agent stops"):
        machine.wait_until_fails("pgrep -u ada -l 'agents|merkavah'", timeout=60)

    with subtest("`merkavah` alone begins anew, in its directory"):
        shown = window("again", "mkdir ~/work; cd ~/work; merkavah", writing, "look: [sh|pwd|]<Return>", "/home/ada/work")
        assert "Good evening." not in shown and "Merkavah" in shown
        machine.wait_until_fails("pgrep -u ada -l 'agents|merkavah'", timeout=60)

    with subtest("`merkavah --continue` goes on with it, and its agent stops too"):
        window("continued", "cd ~/work; merkavah --continue", "/home/ada/work", "Still there?<Return>", "• Still there?")
        machine.wait_until_fails("pgrep -u ada -l 'agents|merkavah'", timeout=60)

    with subtest("an agent that dies says so, and is there again once somebody speaks"):
        window("dies", "merkavah", writing, "look: [sh|pkill -KILL -x agents|]<Return>", "killed by signal 9", "Are you there?<Return>", "I heard this", "Still there?<Return>", "• Still there?")
        machine.wait_until_fails("pgrep -u ada -l 'agents|merkavah'", timeout=60)

    # gio comes back at once, and its terminal, which a menu doesn't have, would take along what it started
    with subtest("so does the desktop's menu, and the key is in the one file that is for it"):
        window("acts", "gio launch ~/.local/share/applications/merkavah.desktop; sleep infinity", writing, "look: [sh|pwd|]<Return>", "/home/ada")
        assert ada("grep -rl the-key ~").split() == ["/home/ada/.local/share/merkavah/api-key"]
  '';
}
