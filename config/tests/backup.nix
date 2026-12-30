# nixos/backup.nix: mattock has what ur kept, a second day's as well, and its login can't delete anything there.
{ pkgs }:
let
  inherit (import ./login-keys.nix { inherit pkgs; }) agentKey;
  machine =
    name:
    { lib, ... }:
    {
      imports = [
        ../nixos/backup.nix
      ];
      options.networking.wireguardMesh = {
        hosts = lib.mkOption { };
        hostKeys = lib.mkOption { };
      };
      config = {
        networking.hostName = name;
        networking.wireguardMesh.hosts.mattock.address = "*";
        networking.wireguardMesh.hostKeys.mattock.mldsa44-ed25519 = builtins.readFile "${agentKey}/key.pub";
        services.openssh.enable = true;
        virtualisation.emptyDiskImages = [ 512 ];
        environment.systemPackages = [ pkgs.btrfs-progs ];
        programs.ssh.extraConfig = ''
          StrictHostKeyChecking no
        '';
      };
    };
in
pkgs.testers.runNixOSTest {
  name = "backup";
  nodes.ur = machine "ur";
  nodes.mattock = machine "mattock";
  testScript = ''
    start_all()
    for node, directory in [(ur, "/persist"), (mattock, "/ssd")]:
        node.wait_for_unit("multi-user.target")
        node.succeed(f"mkfs.btrfs -q /dev/vdb && mkdir -p {directory} && mount /dev/vdb {directory} && systemd-tmpfiles --create")
    mattock.succeed("install -m 600 ${agentKey}/key /etc/ssh/ssh_host_mldsa44_ed25519_key && rm /etc/ssh/ssh_host_mldsa44_ed25519_key.pub")
    copies = "/ssd/persist/scratch/btrbk/ur"

    with subtest("what ur has is copied, and what it adds later"):
        ur.succeed("echo one > /persist/file && systemctl start btrbk-snapshots.service")
        mattock.succeed("systemctl start btrbk-ur.service")
        assert mattock.succeed(f"cat {copies}/*/file") == "one\n"
        ur.succeed("echo two > /persist/file && date -s '+1 day' && systemctl start btrbk-snapshots.service")
        mattock.succeed("date -s '+1 day' && systemctl start btrbk-ur.service")
        assert mattock.succeed(f"cat {copies}/*/file") == "one\ntwo\n"

    with subtest("the newest of a day is copied too"):
        ur.succeed("echo three > /persist/file && date -s '+1 hour' && systemctl start btrbk-snapshots.service")
        mattock.succeed("date -s '+1 hour' && systemctl start btrbk-ur.service")
        assert mattock.succeed(f"cat {copies}/*/file") == "one\ntwo\nthree\n"

    with subtest("mattock's key deletes nothing on ur"):
        ssh = "ssh -o BatchMode=yes -i /etc/ssh/ssh_host_mldsa44_ed25519_key btrbk@ur"
        mattock.succeed(f"{ssh} sudo -n btrfs subvolume show /persist")
        mattock.fail(f"{ssh} 'sudo -n btrfs subvolume delete /persist/.btrbk/persist*'")
        assert ur.succeed("ls /persist/.btrbk | wc -l").strip() == "3"
  '';
}
