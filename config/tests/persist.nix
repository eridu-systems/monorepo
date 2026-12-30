# nixos/persist-contents.nix: what a path holds when it is first persisted survives the switch and a boot with a new `/`, in a store that is mounted only after
# the activation in the initrd too.
{ pkgs, impermanence }:
pkgs.testers.runNixOSTest {
  name = "persist";
  nodes.machine =
    { lib, ... }:
    {
      imports = [
        impermanence.nixosModules.impermanence
        ../nixos/persist-contents.nix
      ];
      # `/` is a tmpfs
      virtualisation.diskImage = null;
      virtualisation.emptyDiskImages = [
        512
        512
      ];
      virtualisation.fileSystems."/persist" = {
        device = "/dev/vda";
        fsType = "ext4";
        autoFormat = true;
        neededForBoot = true;
      };
      virtualisation.fileSystems."/late" = {
        device = "/dev/vdb";
        fsType = "ext4";
        autoFormat = true;
      };
      system.switch.enable = true;
      users.users.alice.isNormalUser = true;
      users.users.bob.isNormalUser = true;
      # the activation makes this home before it comes to the stores
      environment.persistence."/late/store".directories = [
        {
          directory = "/home/bob";
          user = "bob";
          mode = "0700";
        }
      ];
      environment.persistence."/persist" = {
        directories = [
          "/var/lib/nixos"
          "/var/lib/outer/inner"
          "/var/lib/outer"
        ];
        files = [ "/etc/token" ];
        users.alice.directories = [
          ".local/share/game"
          ".ssh"
        ];
      };
      specialisation.unpersisted.configuration.environment.persistence = lib.mkForce { };
    };
  testScript =
    { nodes, ... }:
    ''
      persisted = "${nodes.machine.system.build.toplevel}"
      game = "/home/alice/.local/share/game"

      def check():
          assert machine.succeed(f"cat {game}/save") == "level 3\n"
          assert machine.succeed(f"stat -c '%U %a' {game}").strip() == "alice 750"
          assert machine.succeed("stat -c '%U %a' /home/alice/.local").strip() == "alice 711"
          assert machine.succeed("cat /etc/token") == "secret\n"
          assert machine.succeed("stat -c '%U %a' /etc/token").strip() == "alice 600"
          assert machine.succeed("cat /var/lib/outer/file /var/lib/outer/inner/file") == "outer\ninner\n"
          assert machine.succeed("cat /home/alice/.ssh/key") == "kept\n"
          assert machine.succeed("cat /home/bob/file") == "bob's\n"
          for path in [game, "/home/bob", "/etc/token", "/var/lib/outer", "/var/lib/outer/inner", "/home/alice/.ssh"]:
              machine.succeed(f"mountpoint {path}")

      machine.wait_for_unit("multi-user.target")
      machine.succeed(f"{persisted}/specialisation/unpersisted/bin/switch-to-configuration test")
      machine.fail(f"mountpoint {game}")
      machine.succeed(
          "rm -r /persist/home/alice/.local /persist/var/lib/outer /persist/etc /late/store",
          "echo \"bob's\" > /home/bob/file",
          f"install -d -o alice -m 711 /home/alice/.local && install -d -o alice -m 750 {game}",
          f"echo 'level 3' > {game}/save",
          "echo secret > /etc/token && chown alice /etc/token && chmod 600 /etc/token",
          "mkdir -p /var/lib/outer/inner && echo outer > /var/lib/outer/file && echo inner > /var/lib/outer/inner/file",
          # what the store has already isn't replaced
          "echo kept > /persist/home/alice/.ssh/key && echo stray > /home/alice/.ssh/key",
      )

      with subtest("the switch keeps the contents, owners and modes"):
          machine.succeed(f"{persisted}/bin/switch-to-configuration test")
          check()

      with subtest("another switch changes nothing"):
          machine.succeed(f"echo 'level 3' > {game}/save && {persisted}/bin/switch-to-configuration test")
          check()

      with subtest("they survive a boot"):
          machine.shutdown()
          machine.wait_for_unit("multi-user.target")
          check()
    '';
}
