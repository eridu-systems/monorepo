# nixos/persist.nix over three boots, on two disks as mattock's: `/` is wiped in the initrd, and `/ssd` after `/` is up. What is persisted stays, and an old
# root is kept for 30 days from its wipe.
{ pkgs, impermanence }:
pkgs.testers.runNixOSTest {
  name = "persist-boot";
  node.specialArgs.username = "ada";
  nodes.machine =
    { lib, ... }:
    let
      mount = device: subvolume: neededForBoot: {
        inherit device neededForBoot;
        fsType = "btrfs";
        options = [ "subvol=${subvolume}" ];
      };
    in
    {
      imports = [
        impermanence.nixosModules.impermanence
        ../nixos/persist.nix
      ];
      virtualisation = {
        diskImage = null;
        useDefaultFilesystems = false;
        emptyDiskImages = [
          1024
          512
        ];
        fileSystems = {
          "/" = mount "/dev/vda" "@root" true;
          "/persist" = mount "/dev/vda" "@persist" true;
          "/ssd" = mount "/dev/vdb" "@ssd" false;
          "/ssd/persist" = mount "/dev/vdb" "@ssd-persist" false;
        };
      };
      boot.supportedFilesystems.btrfs = true;
      boot.initrd.systemd.services.install = {
        requiredBy = [ "rollback.service" ];
        before = [ "rollback.service" ];
        requires = [
          "dev-vda.device"
          "dev-vdb.device"
        ];
        after = [
          "dev-vda.device"
          "dev-vdb.device"
        ];
        unitConfig.DefaultDependencies = false;
        serviceConfig.Type = "oneshot";
        path = [
          pkgs.btrfs-progs
          pkgs.coreutils
          pkgs.util-linux
        ];
        script = ''
          install() {
            mkfs.btrfs -q "$1"
            mount --mkdir "$1" /install
            for name in "''${@:2}"; do btrfs subvolume create "/install/$name"; done
          }
          ! blkid /dev/vda || exit 0
          install /dev/vda @root-blank @root @persist
          umount /install
          install /dev/vdb @ssd-blank @ssd @ssd-persist
          umount /install
        '';
      };
      persist.wiped."/ssd" = "@ssd";
      services.openssh.enable = true;
      users.users.ada.isNormalUser = true;
      environment.persistence."/persist".users.ada.directories = [ "GIT" ];
      environment.persistence."/ssd/persist/scratch".users.ada.directories = [ "Steam" ];
    };
  testScript = ''
    def boot():
        machine.wait_for_unit("multi-user.target")
        machine.succeed("mountpoint /home/ada/GIT", "mountpoint /home/ada/Steam")
        machine.fail("systemctl is-failed wipe-ssd.service")

    def old_roots(device):
        machine.succeed(f"mount --mkdir {device} /top")
        names = machine.succeed("ls /top/old_roots").split()
        machine.succeed("umount /top")
        return names

    boot()
    machine.succeed("echo kept | tee /home/ada/GIT/file /home/ada/Steam/file")
    machine.succeed("touch /stray /ssd/stray && sync")

    with subtest("a boot wipes what isn't persisted"):
        machine.crash()
        boot()
        machine.succeed("grep kept /home/ada/GIT/file", "grep kept /home/ada/Steam/file")
        machine.fail("ls /stray")
        machine.fail("ls /ssd/stray")

    with subtest("so do the next ones, where nothing had changed since"):
        for count in [3, 4]:
            machine.crash()
            boot()
            assert len(old_roots("/dev/vdb")) == count, old_roots("/dev/vdb")
        assert len(old_roots("/dev/vda")) == 4, old_roots("/dev/vda")

    with subtest("an old root goes 30 days after its wipe"):
        machine.succeed("mount /dev/vdb /top && touch -d '31 days ago' /top/old_roots/* && umount /top && sync")
        machine.crash()
        boot()
        assert len(old_roots("/dev/vdb")) == 1, old_roots("/dev/vdb")
  '';
}
