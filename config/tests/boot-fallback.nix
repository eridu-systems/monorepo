# nixos/boot-fallback.nix: generations that fail in the initrd give way to the one that booted, though the menu has room only for newer ones.
{ pkgs }:
let
  common = {
    imports = [ ../nixos/boot-fallback.nix ];
    virtualisation.useBootLoader = true;
    virtualisation.useEFIBoot = true;
    boot.loader.systemd-boot.enable = true;
    boot.loader.systemd-boot.configurationLimit = 2;
    boot.loader.efi.canTouchEfiVariables = true;
    boot.loader.timeout = 0;
    system.switch.enable = true;
    nix.enable = true;
    environment.etc."machine-id".text = "1234567890abcdef1234567890abcdef\n";
  };
  bad = name: {
    imports = [ common ];
    environment.etc.name.text = name;
    boot.initrd.systemd.services.broken = {
      requiredBy = [ "initrd-switch-root.service" ];
      before = [ "initrd-switch-root.service" ];
      after = [ "initrd-switch-root.target" ];
      unitConfig.DefaultDependencies = false;
      serviceConfig.Type = "oneshot";
      serviceConfig.ExecStart = "/bin/false";
    };
  };
in
pkgs.testers.runNixOSTest {
  name = "boot-fallback";
  nodes = {
    machine =
      { nodes, ... }:
      {
        imports = [ common ];
        system.extraDependencies = map (node: node.system.build.toplevel) [
          nodes.good
          nodes.bad1
          nodes.bad2
        ];
      };
    good = {
      imports = [ common ];
      environment.etc.name.text = "good";
    };
    bad1 = bad "bad1";
    bad2 = bad "bad2";
  };
  testScript =
    { nodes, ... }:
    ''
      def install(system):
          machine.succeed(
              f"nix-env -p /nix/var/nix/profiles/system --set {system}",
              f"{system}/bin/switch-to-configuration boot",
          )

      def booted():
          machine.wait_for_unit("multi-user.target")
          return machine.succeed("readlink -f /run/booted-system").strip()

      def entry(system):
          return machine.succeed(f"grep -lF 'init={system}/init ' /boot/loader/entries/*.conf").strip()

      machine.start(allow_reboot=True)
      assert booted() == "${nodes.machine.system.build.toplevel}"

      with subtest("a good generation boots, and counts as good"):
          install("${nodes.good.system.build.toplevel}")
          assert "+3.conf" in entry("${nodes.good.system.build.toplevel}")
          machine.reboot()
          assert booted() == "${nodes.good.system.build.toplevel}"
          machine.wait_for_unit("systemd-bless-boot.service")
          machine.wait_for_unit("remember-booted.service")
          assert "+" not in entry("${nodes.good.system.build.toplevel}")

      with subtest("after three tries of the newest, the one that booted is back"):
          install("${nodes.bad1.system.build.toplevel}")
          install("${nodes.bad2.system.build.toplevel}")
          machine.succeed("nix-env -p /nix/var/nix/profiles/system --delete-generations old && nix-store --gc")
          print(machine.succeed("cat /boot/loader/loader.conf; ls /boot/loader/entries"))
          machine.reboot()
          assert booted() == "${nodes.good.system.build.toplevel}"
          assert "+0-3.conf" in entry("${nodes.bad2.system.build.toplevel}")
          assert "+3.conf" in entry("${nodes.bad1.system.build.toplevel}")

      with subtest("and stays, until something new is installed"):
          machine.reboot()
          assert booted() == "${nodes.good.system.build.toplevel}"
    '';
}
