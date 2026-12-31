# VM test of nixos/computer.nix.
{
  pkgs,
  merkavah,
}:
pkgs.testers.runNixOSTest {
  name = "computer";
  node.specialArgs = { inherit merkavah; };
  nodes.machine =
    { lib, ... }:
    {
      imports = [
        ../nixos/web-browser.nix
        ../nixos/computer.nix
      ];
      virtualisation.memorySize = 3072;
      environment.systemPackages = [ pkgs.python3 ];
      environment.variables.PYTHONPATH = "${pkgs.python3Packages.cbor2}/${pkgs.python3.sitePackages}";
      users.groups = lib.genAttrs [ "agents" "enki" "ninshubur" ] (_: { });
      users.users = lib.genAttrs [ "enki" "ninshubur" ] (name: {
        isSystemUser = true;
        group = name;
        home = "/data/${name}";
        createHome = true;
      });
      services.computer = {
        enki.home = "/data/enki";
        ninshubur = {
          home = "/data/ninshubur";
          reach = [
            "127.0.0.1:8000"
            "192.168.1.1:8000"
          ];
        };
      };
    };
  testScript = ''
    machine.succeed("ip address add 203.0.113.1/32 dev lo && ip address add 192.168.1.1/32 dev lo")
    for place, address in [("public", "203.0.113.1"), ("loopback", "127.0.0.1"), ("local", "192.168.1.1")]:
        machine.succeed(f"mkdir -p /srv/{place} && echo '<p id=p></p><script>p.textContent = \"canary\" + \"-{place}\"</script>' > /srv/{place}/index.html")
        machine.succeed(f"systemd-run --unit canary-{place} python3 -m http.server --bind {address} --directory /srv/{place} 8000")
    machine.succeed("""cat > /tmp/ask.py <<'END'
    import cbor2, http.client, socket, sys
    path, *asked = sys.argv[1:]
    def ask(method, question):
        connection = http.client.HTTPConnection("computer")
        connection.sock = socket.socket(socket.AF_UNIX)
        connection.sock.connect(path)
        connection.request("POST", "/" + method, cbor2.dumps(question))
        right, answer = cbor2.loads(connection.getresponse().read())
        return answer if right else sys.exit(answer)
    print(ask("text", ask("open", asked[0])))
    END""")
    machine.wait_for_unit("computer-browser-enki.socket")
    machine.wait_for_unit("squid.service")
    machine.wait_for_open_port(8000, "203.0.113.1")

    def says(agent, address):
        status, text = machine.execute(f"runuser -u {agent} -- env PYTHONPATH=$PYTHONPATH python3 /tmp/ask.py /run/computer/{agent}/browser.sock {address} 2>&1")
        print(agent, address, status, text)
        return text

    with subtest("a page is read, whose scripts have run"):
        machine.fail("pgrep chromium")
        assert "canary-public" in says("enki", "http://203.0.113.1:8000/")

    with subtest("a page may draw with WebGL, which there is no graphics card for"):
        machine.succeed("""echo "<p id=p></p><script>p.textContent = document.createElement('canvas').getContext('webgl2') ? 'canary-drawn' : 'nothing'</script>" > /srv/public/drawing.html""")
        assert "canary-drawn" in says("enki", "http://203.0.113.1:8000/drawing.html")

    with subtest("neither the loopback nor a local network is reached, nor a file"):
        for address in ["http://127.0.0.1:8000/", "http://localhost:8000/", "http://192.168.1.1:8000/"]:
            assert "canary" not in says("enki", address)
        assert "only http" in says("enki", "file:///etc/passwd")

    with subtest("unless the agent's unit says so"):
        assert "canary-public" in says("ninshubur", "http://203.0.113.1:8000/")
        assert "canary-loopback" in says("ninshubur", "http://127.0.0.1:8000/")
        assert "canary-local" in says("ninshubur", "http://192.168.1.1:8000/")

    with subtest("the browser sees of the agent's home only its profile, and nobody else may ask it"):
        machine.succeed("runuser -u enki -- touch /data/enki/ledger.db")
        inside = "nsenter -m -t $(systemctl show -P MainPID computer-browser-enki) ${pkgs.coreutils}/bin/ls -A"
        assert machine.succeed(f"{inside} /data/enki").split() == [".local"]
        machine.fail("runuser -u ninshubur -- env PYTHONPATH=$PYTHONPATH python3 /tmp/ask.py /run/computer/enki/browser.sock http://203.0.113.1:8000/")
        print(machine.succeed("systemctl show -P MemoryPeak computer-browser-enki"))

    with subtest("it ends in order, and starts again when it is asked"):
        machine.succeed("systemctl stop computer-browser-enki.service")
        assert machine.succeed("systemctl show -P Result computer-browser-enki").strip() == "success"
        assert "canary-public" in says("enki", "http://203.0.113.1:8000/")
  '';
}
