# nixos/ledger-copies.nix and nixos/board.nix: what a ledger said was written is there after a power cut, and after the loss of its disk, but for the last seconds then. Those who use it go on where it is, with nothing twice.
{
  pkgs,
  kushim,
  merkavah,
}:
let
  keyOf =
    name:
    pkgs.runCommand "host-key-${name}" { nativeBuildInputs = [ pkgs.openssh ]; } ''
      mkdir $out
      for type in ed25519 mldsa44-ed25519; do
        ssh-keygen -q -t $type -N "" -C ${name} -f $out/$type
      done
    '';
  keys = pkgs.lib.genAttrs [ "ur" "eridu" ] keyOf;
  types = {
    ed25519 = "/etc/ssh/ssh_host_ed25519_key";
    mldsa44-ed25519 = "/etc/ssh/ssh_host_mldsa44_ed25519_key";
  };
  compiler = merkavah.legacyPackages.x86_64-linux.ghcWithPackages (p: [
    p.aeson
    p.facetious
    p.kushim
    p.text
    p.time
  ]);
  users = pkgs.runCommand "ledger-users" { nativeBuildInputs = [ compiler ]; } ''
    mkdir -p $out/bin
    ghc -XGHC2024 -XBlockArguments -XDerivingStrategies -XDeriveAnyClass -XOverloadedStrings -XOverloadedRecordDot -XDuplicateRecordFields -XNoFieldSelectors -Wall -Werror -threaded -outputdir . -o $out/bin/ledger-user ${./ledger-copies.hs}
  '';
  machine =
    name:
    { config, lib, ... }:
    {
      imports = [ ../nixos/ledger-copies.nix ];
      options.networking.wireguardMesh = {
        address = lib.mkOption { };
        hub = lib.mkOption { };
        hosts = lib.mkOption { };
        hostKey = lib.mkOption { };
        loginKeyFile = lib.mkOption { };
        tcpPortsFrom = lib.mkOption { };
      };
      config = {
        networking.hostName = name;
        networking.wireguardMesh = {
          address = config.networking.primaryIPAddress;
          hub = "eridu";
          hosts.ur.address = "192.168.1.2";
          hosts.eridu.address = "192.168.1.1";
          hostKey = lib.mapAttrs (_: key: lib.fileContents "${key}/mldsa44-ed25519.pub") keys;
          loginKeyFile = types.mldsa44-ed25519;
        };
        networking.firewall.enable = false;
        services.openssh = {
          enable = true;
          hostKeys = lib.mapAttrsToList (type: path: { inherit type path; }) types;
        };
        system.activationScripts.hostKey = ''
          mkdir -p /etc/ssh
          ${lib.concatStrings (
            lib.mapAttrsToList (type: path: "install -m 600 ${keys.${name}}/${type} ${path}\n") types
          )}
        '';
      };
    };
in
pkgs.testers.runNixOSTest {
  name = "ledger-copies";
  globalTimeout = 900;
  node.specialArgs = { inherit kushim; };
  nodes.eridu = {
    imports = [ (machine "eridu") ];
    environment.systemPackages = [ users ];
  };
  nodes.ur = {
    imports = [
      (machine "ur")
      ../nixos/board.nix
    ];
    services.board.guests = "/etc/guests";
    virtualisation.emptyDiskImages = [ 1024 ];
    virtualisation.fileSystems."/data" = {
      device = "/dev/vdb";
      fsType = "btrfs";
      autoFormat = true;
      options = [ "compress=zstd:1" ];
    };
  };
  testScript = ''
    import os

    def arguments(role):
        return f"{role} 192.168.1.2:7274 /root/key"

    def count():
        return int(eridu.succeed(f"timeout 60 ledger-user {arguments('count')}"))

    def begin(role):
        eridu.succeed(f"systemd-run --unit {role} --collect -p StandardOutput=append:/root/{role} -p Restart=always -p RestartSec=1 -p StartLimitIntervalSec=0 /run/current-system/sw/bin/ledger-user {arguments(role)}")

    def end():
        eridu.succeed("systemctl stop ask answer")

    def newest():
        return [int(word) for word in eridu.succeed("tail -n 1 /root/ask").split()]

    def served():
        ur.wait_for_unit("board.service")
        ur.wait_for_open_port(7274, "192.168.1.2")

    def back():
        ur.start()
        served()

    start_all()
    eridu.wait_for_unit("sshd.service")
    guest = eridu.succeed(f"ledger-user {arguments('identity')}").strip()
    ur.succeed(f"echo 'user {guest}' > /etc/guests; sync")
    served()
    begin("ask")
    begin("answer")

    with subtest("ur logs in with its ML-DSA key"):
        eridu.wait_until_succeeds("journalctl -u 'sshd*' | grep 'Accepted publickey for ledgers-of-ur .* MLDSA44-ED25519'")
        eridu.fail("journalctl -u 'sshd*' | grep 'Accepted publickey for ledgers-of-ur .* ssh2: ED25519 '")

    with subtest("the login shows nothing but the copies"):
        login = "-q -i ${types.mldsa44-ed25519} -o StrictHostKeyChecking=no"
        seen = ur.succeed(f"sftp {login} -b - ledgers-of-ur@192.168.1.1 <<< $'ls -1 /\ndf /copies'")
        assert "/copies\n" in seen.replace("\r", "") and "%Capacity" in seen and "/data" not in seen
        ur.succeed(f"timeout 5 ssh {login} ledgers-of-ur@192.168.1.1 'touch /copies/new' < /dev/null || true")
        eridu.fail("test -e /data/ledger-copies/ur/copies/new")

    with subtest("a power cut takes nothing that was said to be written"):
        for _ in range(2):
            ur.sleep(8)
            ur.crash()
            end()
            written, _ = newest()
            back()
            begin("answer")
            there = count()
            print(f"power cut: {written} written, {there} there")
            assert there >= written > 0
            begin("ask")

    with subtest("without its disk, the ledger comes back from the copy, and goes on"):
        ur.sleep(30)
        ur.crash()
        end()
        written, at = newest()
        os.remove(os.path.join(ur.state_dir, "empty0.qcow2"))
        back()
        begin("answer")
        there = count()
        behind = at - int(eridu.succeed(f"grep '^{there} ' /root/ask | tail -n 1 | cut -d' ' -f2"))
        print(f"lost disk: {written} written, {there} there, {behind} s behind")
        assert behind < 20
        begin("ask")

    with subtest("what stands still is copied whole, and the service doesn't start without the copy"):
        ur.sleep(5)
        end()
        begin("answer")
        written = count()
        eridu.sleep(25)
        ur.succeed("systemctl start ledger-copies-check")
        ur.succeed("journalctl -u ledger-copies-check | grep ' in the copy, which is ok'")
        ur.succeed("systemctl stop board ledger-copies; mv /data/board/ledger.db /data/board/moved")
        ur.fail("systemctl start ledger-copies-check")
        ur.succeed("journalctl -u ledger-copies-check | grep 'is gone, and has a copy'")
        ur.crash()
        os.remove(os.path.join(ur.state_dir, "empty0.qcow2"))
        eridu.succeed("systemctl stop sshd.service")
        ur.start()
        ur.wait_until_succeeds("journalctl -u board | grep -i 'connection refused'")
        ur.fail("test -e /data/board/ledger.db")
        eridu.succeed("systemctl start sshd.service")
        served()
        assert count() == written
        print(ur.succeed("journalctl -u ledger-copies -o cat; ls -laR /data/board | head -50"))
        print(eridu.succeed("du -sh /data/ledger-copies"))
  '';
}
