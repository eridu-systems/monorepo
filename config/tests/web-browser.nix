# VM test of nixos/web-browser.nix.
{ pkgs, merkavah }:
pkgs.testers.runNixOSTest {
  name = "web-browser";
  node.specialArgs = { inherit merkavah; };
  nodes.machine = {
    imports = [ ../nixos/web-browser.nix ];
    virtualisation.memorySize = 3072;
    environment.systemPackages = [
      pkgs.curl
      pkgs.python3
    ];
    # agents-host.nix, which has them, isn't imported
    users.groups.agents = { };
  };
  testScript = ''
    import json

    PAGE = "<p id=p></p><script>p.textContent = 'canary' + '-PLACE'</script>"
    machine.succeed("ip address add 203.0.113.1/32 dev lo")
    for place, address in [("public", "203.0.113.1"), ("loopback", "127.0.0.1"), ("local", "192.168.1.1")]:
        machine.succeed(f"mkdir -p /srv/{place}")
        machine.succeed(f"cat > /srv/{place}/index.html <<'END'\n{PAGE.replace('PLACE', place)}\nEND")
        machine.succeed(f"systemd-run --unit canary-{place} python3 -m http.server --bind {address} --directory /srv/{place} 8000")
    machine.wait_for_unit("web-browser.socket")
    machine.wait_for_unit("squid.service")
    machine.wait_for_open_port(8000, "203.0.113.1")

    def drawn(url):
        answer = machine.succeed(f"curl -s --unix-socket /run/web-browser/browser.sock http://localhost/ -d '{json.dumps(url)}'")
        print(url, answer[:500])
        return answer

    with subtest("the browser reaches an address outside the local networks, through squid, and runs the page's script"):
        assert "canary-public" in drawn("http://203.0.113.1:8000/")

    with subtest("but neither the host's loopback nor a local network"):
        assert "canary-loopback" not in drawn("http://127.0.0.1:8000/")
        assert "canary-local" not in drawn("http://192.168.1.1:8000/")

    with subtest("nor a file"):
        assert "root:" not in drawn("file:///etc/passwd")

    with subtest("nothing of a page is left once it is drawn, and only the agents' group may ask"):
        machine.fail("pgrep chromium")
        machine.fail("ls -d /tmp/systemd-private-*-web-browser.service-*/tmp/merkavah-page*")
        assert machine.succeed("stat -c '%U:%G %a' /run/web-browser/browser.sock").strip() == "root:agents 660"
  '';
}
