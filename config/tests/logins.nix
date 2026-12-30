# nixos/logins.nix and logins-client.nix over the mesh, with the agents on ur: who logs in to which machine with which key, what they
# may do there, and what is left of a session that ends.
{ pkgs }:
let
  inherit (import ./login-keys.nix { inherit pkgs; })
    agentKey
    firstKey
    secondKey
    thirdKey
    loginKeys
    ;
  wireguardKeys = import ./mesh-keys.nix;
  addresses = {
    eridu = "10.99.0.1";
    mattock = "10.99.0.2";
    ur = "10.99.0.4";
  };
  hostKeys = pkgs.lib.mapAttrs (
    name: _:
    pkgs.runCommand "host-key-${name}" { nativeBuildInputs = [ pkgs.openssh ]; } ''
      mkdir $out
      ssh-keygen -q -t mldsa44-ed25519 -N "" -C ${name} -f $out/key
    ''
  ) addresses;
  machine =
    name:
    { nodes, lib, ... }:
    {
      imports = [
        ../nixos/logins.nix
        ../nixos/wireguard.nix
      ];
      networking.wireguardMesh = {
        hosts = lib.mapAttrs (host: address: {
          inherit address;
          publicKey = wireguardKeys.${host}.public;
        }) addresses;
        hostKeys = lib.mapAttrs (_: key: {
          mldsa44-ed25519 = lib.fileContents "${key}/key.pub";
        }) hostKeys;
        endpoint = nodes.eridu.networking.primaryIPAddress;
        privateKeyFile = "/etc/wg0.key";
      };
      environment.etc."wg0.key" = {
        text = wireguardKeys.${name}.private;
        mode = "0400";
      };
      networking.extraHosts = lib.mkForce "";
      services.openssh = {
        enable = true;
        openFirewall = false;
        hostKeys = [
          {
            type = "mldsa44-ed25519";
            path = "/etc/ssh/host_key";
          }
        ];
      };
      systemd.tmpfiles.rules = [ "C /etc/ssh/host_key 0600 root root - ${hostKeys.${name}}/key" ];
    };
in
pkgs.testers.runNixOSTest {
  name = "logins";
  node.specialArgs = {
    inherit loginKeys;
    agentsHost = "ur";
  };
  nodes = {
    eridu = {
      imports = [ (machine "eridu") ];
      networking.nftables.enable = true;
    };
    mattock = machine "mattock";
    ur =
      { lib, ... }:
      {
        imports = [
          (machine "ur")
          ../nixos/logins-client.nix
        ];
        systemd.tmpfiles.rules = lib.mkAfter [
          "C /data/mrkvh-gateway/id_mldsa44_ed25519 0640 root mrkvh-gateway - ${agentKey}/key"
        ];
      };
  };
  testScript = ''
    import shlex
    import time

    start_all()
    for node in [eridu, mattock, ur]:
        node.wait_for_unit("multi-user.target")
        node.wait_for_open_port(22)
    for address in ["10.99.0.1", "10.99.0.2"]:
        ur.wait_until_succeeds(f"ping -c1 -W2 {address}")
    eridu.wait_until_succeeds("ping -c1 -W2 10.99.0.2")

    HOSTS = ["eridu", "mattock", "ur"]
    KEYS = {"first": "${firstKey}", "second": "${secondKey}", "third": "${thirdKey}"}
    for name, key in {**KEYS, "other": "${agentKey}"}.items():
        ur.succeed(f"mkdir -p /homes/{name}/.ssh && install -m 600 {key}/key /homes/{name}/.ssh/sudoer && chown -R nobody /homes/{name}")
    eridu.succeed("install -m 600 ${agentKey}/key /root/agent && install -m 600 ${secondKey}/key /root/second")

    # as an agent's unit runs it
    def ssh(destination, command="true", home="other", options=""):
        unit = f"systemd-run --quiet --wait --pipe --collect --property=User=nobody --property=SupplementaryGroups=mrkvh-gateway --property=NoNewPrivileges=yes --property=IPAddressDeny=localhost --setenv=HOME=/homes/{home}"
        login = f"ssh -o BatchMode=yes {options} {destination} {shlex.quote(command)} 2>&1"
        return f"{unit} -- /run/current-system/sw/bin/bash -c {shlex.quote(login)}"

    def refused(node, command):
        status, said = node.execute(command)
        assert status == 255 and "Permission denied" in said, (status, said)

    with subtest("sudoer logs in to every machine, the agents' own too, with each of its keys, and is root with sudo"):
        for host in HOSTS:
            for home in KEYS:
                said = ur.succeed(ssh(f"sudoer@{host}", "id -un; id -Gn; echo $HOME; sudo id -u; cat /etc/hostname", home))
                assert said.split() == ["sudoer", "sudoer", "/home/sudoer", "0", host], said

    with subtest("agent is who logs in where no user is named, on mattock alone, and has no sudo"):
        assert ur.succeed(ssh("mattock", "id -un; echo $HOME; cat /etc/hostname")).split() == ["agent", "/home/agent", "mattock"]
        ur.fail(ssh("mattock", "sudo -n true"))
        refused(ur, ssh("ur"))
        refused(ur, ssh("agent@eridu", options="-i /data/mrkvh-gateway/id_mldsa44_ed25519"))

    with subtest("no key opens the other user"):
        for host in HOSTS:
            refused(ur, ssh(f"sudoer@{host}"))
        refused(ur, ssh("agent@mattock", options="-F none -i /homes/second/.ssh/sudoer -o HostName=10.99.0.2", home="second"))

    with subtest("the right keys are refused from a machine that the agents don't run on"):
        refused(eridu, "ssh -o BatchMode=yes -i /root/agent agent@10.99.0.2 true 2>&1")
        for address in ["10.99.0.1", "10.99.0.2", "10.99.0.4"]:
            refused(eridu, f"ssh -o BatchMode=yes -i /root/second sudoer@{address} true 2>&1")

    with subtest("sshd's log has the key that logged in, and sudo's the command and how it ended"):
        status, said = ur.execute(ssh("sudoer@mattock", "sudo sh -c 'echo partial; exit 7'", "second"))
        assert (status, said) == (7, "partial\n"), (status, said)
        logins = mattock.succeed("journalctl -t sshd-session --no-pager -o cat")
        for key in KEYS.values():
            fingerprint = mattock.succeed(f"ssh-keygen -l -f {key}/key.pub | cut -d' ' -f2").strip()
            assert any("Accepted publickey for sudoer" in line and fingerprint in line for line in logins.splitlines()), logins
        entries = mattock.succeed("journalctl -t sudo --no-pager -o cat")
        assert any("sudoer" in line and "exit 7" in line and "EXIT=7" in line for line in entries.splitlines()), entries

    with subtest("nix's, CI's and the deploys' logins keep their user and their key"):
        for user in ["nixbuild", "ci", "deploy"]:
            said = ur.succeed(f"ssh -G {user}@mattock")
            assert f"user {user}\n" in said and "hostname 10.99.0.2\n" in said and "mrkvh-gateway" not in said, said

    with subtest("many failed logins from the agents' address don't shut out the next one"):
        for _ in range(20):
            refused(ur, ssh("sudoer@mattock"))
        ur.succeed(ssh("mattock"))

    with subtest("the agents' logins, and what survives them, are in a slice with limits"):
        uid = mattock.succeed("id -u agent").strip()
        total = int(mattock.succeed("awk '/^MemTotal/ { print $2 }' /proc/meminfo")) * 1024
        limits = dict(line.split("=") for line in mattock.succeed(f"systemctl show user-{uid}.slice -p CPUWeight -p MemoryMax -p MemorySwapMax").split())
        assert limits["CPUWeight"] == "10" and limits["MemorySwapMax"] == str(4 * 2**30), limits
        assert abs(int(limits["MemoryMax"]) - 0.5 * total) < 0.01 * total, (limits, total)
        assert f"/user-{uid}.slice/" in ur.succeed(ssh("mattock", "cat /proc/self/cgroup"))
        ur.succeed(ssh("mattock", "survive --unit=survivor sleep 600"))
        assert f"/user-{uid}.slice/" in ur.succeed(ssh("mattock", "survivors show -P ControlGroup survivor"))

    with subtest("what a session leaves behind ends with it, but for what survive started"):
        ur.succeed(ssh("mattock", "setsid sleep 601 > /dev/null 2>&1 < /dev/null &"))
        mattock.wait_until_fails("pgrep -f '[s]leep 601'", timeout=30)
        ur.succeed(ssh("mattock", "survivors is-active survivor && survivors stop survivor"))
        ur.fail(ssh("mattock", "survivors is-active survivor"))

    with subtest("a machine that stops answering is an error within seconds"):
        mattock.block()
        start = time.monotonic()
        ur.fail(ssh("mattock"))
        assert time.monotonic() - start < 20
        mattock.unblock()
  '';
}
