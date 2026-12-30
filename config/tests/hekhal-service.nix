# The hekhal user service and socket of nixos/hekhal.nix under a real user
# manager, with the real program, and clients on a pty (tmux).
{ pkgs, apps }:
let
  # another build of the same program: the same sources with another store
  # path, which is what a deploy of a changed hekhal gives the running server
  newer = apps.hekhal.passthru.unwrapped.overrideAttrs (previous: {
    postInstall = (previous.postInstall or "") + "# a newer build\n";
  });
in
pkgs.testers.runNixOSTest {
  name = "hekhal-service";
  defaults = ../../nix/vm-store.nix;
  nodes.machine = {
    imports = [ ../nixos/hekhal.nix ];
    _module.args.apps = apps;
    users.users.alice = {
      isNormalUser = true;
      uid = 1000;
      linger = true;
    };
    environment.systemPackages = [
      pkgs.tmux
      pkgs.python3
    ];
    virtualisation.memorySize = 4096;
    virtualisation.cores = 2;
  };
  testScript = ''
    import datetime
    import shlex

    socket = "${apps.hekhal.passthru.unwrapped}".split("/")[-1] + ".sock"
    environment = "XDG_RUNTIME_DIR=/run/user/1000 DBUS_SESSION_BUS_ADDRESS=unix:path=/run/user/1000/bus HOME=/home/alice"

    def alice(command):
        return machine.succeed(f"runuser -u alice -- env {environment} bash -c {shlex.quote(command)}")

    def terminal(name, command):
        alice(f"tmux new-session -d -x 120 -y 40 -s {name} -c /home/alice {shlex.quote(command)}")

    # on a loaded machine a server takes longer to start than its client waits, so the window is opened again, as a person would
    def window(name, command="${apps.hekhal}/bin/hekhal"):
        terminal(name, f"while {command} 2>&1 >/dev/tty | grep -q 'has not answered'; do :; done")

    def shows(name, text, seconds=300):
        try:
            machine.wait_until_succeeds(f"runuser -u alice -- tmux capture-pane -p -t {name} | grep -F -- {shlex.quote(text)}", timeout=datetime.timedelta(seconds=seconds))
        except Exception:
            print(alice(f"tmux capture-pane -p -t {name}"))
            raise

    # a statement run from the minibuffer opens it again with its "(", so
    # only the first statement of a window starts with one
    reopened = set()

    def runs(name, statement):
        text = statement + ")" if name in reopened else "(" + statement + ")"
        alice(f"tmux send-keys -t {name} -l {shlex.quote(text)}")
        alice(f"tmux send-keys -t {name} Enter")
        reopened.add(name)

    def computes(name):
        runs(name, "7*191")
        shows(name, "1337")

    machine.wait_for_unit("multi-user.target")
    machine.wait_for_unit("user@1000.service")
    alice("systemctl --user is-active default.target hekhal.socket")
    machine.fail(f"runuser -u alice -- env {environment} systemctl --user is-active hekhal.service")
    alice("systemd-run --user --unit=desktop --property=BindsTo=graphical-session.target sleep infinity")
    machine.wait_until_succeeds(f"runuser -u alice -- env {environment} systemctl --user is-active hekhal.service", timeout=datetime.timedelta(seconds=60))

    with subtest("a window of the warm service draws and runs statements"):
        window("warm")
        shows("warm", "All")
        computes("warm")

    with subtest("a window's programs have its own environment, not the server's"):
        window("own", "env XDG_CONFIG_HOME=/home/alice/own ${apps.hekhal}/bin/hekhal")
        shows("own", "All")
        runs("own", "[sh|echo \"config=$XDG_CONFIG_HOME ghc=''${GHC_PACKAGE_PATH-}.\"|]")
        shows("own", "config=/home/alice/own ghc=.")
        alice("tmux kill-session -t own")

    with subtest("windows are served by one process, and a restart of the socket ends it and its windows"):
        window("second")
        shows("second", "All")
        machine.succeed("test $(pgrep -c -u alice -f 'bin/[h]ekhal-server .*--server') -eq 1")
        server = machine.succeed("pgrep -u alice -f 'bin/[h]ekhal-server .*--server'").strip()
        alice("systemctl --user restart hekhal.socket")
        machine.wait_until_fails(f"test -d /proc/{server}")
        window("third")
        shows("third", "All")
        computes("third")
        machine.succeed("test $(pgrep -c -u alice -f 'bin/[h]ekhal-server .*--server') -eq 1")

    with subtest("definitions and bindings of one window are in the others, and a statement that fails leaves the others"):
        window("fourth")
        shows("fourth", "All")
        runs("third", "double n = n * 2 :: Int")
        runs("third", "x <- pure (5 :: Int)")
        shows("third", "bound x")
        runs("fourth", "double 21")
        shows("fourth", "42")
        runs("fourth", "x * 111")
        shows("fourth", "555")
        runs("third", "error \"boom\" :: IO ()")
        shows("third", "boom")
        computes("third")
        computes("fourth")

    with subtest("the first window of a service that nothing has loaded yet has the RC module"):
        alice("systemctl --user stop hekhal.socket hekhal.service")
        machine.succeed("test $(pgrep -c -u alice -f 'bin/[h]ekhal-server .*--server') -eq 0")
        alice("systemctl --user start hekhal.socket")
        window("cold")
        shows("cold", "All")
        computes("cold")

    with subtest("a newer build's window starts its own server, the older one goes when its windows do, and the newer one stays"):
        older = machine.succeed("pgrep -u alice -f 'bin/[h]ekhal-server .*--server'").strip()
        newer_window = "${newer}/bin/hekhal"
        newer_servers = "pgrep -u alice -f '^${newer}/bin/hekhal-server .*--server'"
        window("newer1", newer_window)
        shows("newer1", "All")
        computes("newer1")
        newer_server = machine.succeed(newer_servers).strip()
        window("newer2", newer_window)
        shows("newer2", "All")
        computes("newer2")
        machine.succeed(f"test $({newer_servers}) = {newer_server}")
        # the older build's windows go on
        computes("cold")
        machine.succeed(f"test -d /proc/{older}")
        alice("tmux kill-session -t cold")
        machine.wait_until_fails(f"test -d /proc/{older}")
        alice("tmux kill-session -t newer1")
        alice("tmux kill-session -t newer2")
        window("newer3", newer_window)
        shows("newer3", "All")
        machine.succeed(f"test $({newer_servers}) = {newer_server}")
        alice("tmux kill-session -t newer3")

    with subtest("a window of the build of the unit, started again, gets its server, which retires the newer one"):
        window("final")
        shows("final", "All")
        computes("final")
        machine.wait_until_fails(f"test -d /proc/{newer_server}")
        current = machine.succeed("pgrep -u alice -f 'bin/[h]ekhal-server .*--server'").strip()
        machine.succeed(f"tr '\\0' ' ' < /proc/{current}/cmdline | grep -F ${apps.hekhal}/bin/hekhal-server")

    with subtest("a client whose server does not answer gives up with a message"):
        alice("mkdir -p -m 700 /tmp/silent/hekhal")
        terminal("listener", f"python3 -c \"import socket,time; s=socket.socket(socket.AF_UNIX); s.bind('/tmp/silent/hekhal/{socket}'); s.listen(8); time.sleep(600)\"")
        machine.wait_until_succeeds(f"runuser -u alice -- python3 -c \"import socket; socket.socket(socket.AF_UNIX).connect('/tmp/silent/hekhal/{socket}')\"")
        terminal("silent", "XDG_RUNTIME_DIR=/tmp/silent ${apps.hekhal}/bin/hekhal; echo STATUS=$?; sleep 600")
        shows("silent", "has not answered", 30)
        shows("silent", "STATUS=1", 5)
  '';
}
