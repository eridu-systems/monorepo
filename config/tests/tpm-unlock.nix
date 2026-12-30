# nixos/tpm-unlock.nix: the disk opens by itself after an update too, but not for another boot program, nor does the initrd boot another disk in its place.
{ pkgs, lanzaboote }:
let
  uuid = "11111111-2222-3333-4444-555555555555";
  # any program will do, once its header calls it a driver of the firmware's (EFI_IMAGE_SUBSYSTEM_EFI_BOOT_SERVICE_DRIVER, 11)
  driver = pkgs.runCommand "driverx64.efi" { nativeBuildInputs = [ pkgs.python3 ]; } ''
    python3 -c 'import sys, struct
    program = bytearray(open(sys.argv[1], "rb").read())
    struct.pack_into("<H", program, struct.unpack_from("<I", program, 0x3C)[0] + 24 + 68, 11)
    open(sys.argv[2], "wb").write(program)' ${pkgs.systemd}/lib/systemd/boot/efi/addonx64.efi.stub $out
  '';
in
pkgs.testers.runNixOSTest {
  name = "tpm-unlock";
  globalTimeout = 900;
  nodes.machine =
    { config, lib, ... }:
    let
      encrypted = {
        boot.initrd.luks.devices = lib.mkOverride 5 {
          cryptroot = {
            device = "/dev/vdb";
            crypttabExtraOpts = [
              "tpm2-device=auto"
              "fixate-volume-key=${config.tpmUnlock.volumeKeyID}"
            ];
          };
        };
        virtualisation.rootDevice = "/dev/mapper/cryptroot";
      };
    in
    {
      imports = [
        lanzaboote.nixosModules.lanzaboote
        ../nixos/tpm-unlock.nix
      ];
      virtualisation = {
        emptyDiskImages = [
          512
          512
        ];
        useBootLoader = true;
        useEFIBoot = true;
        mountHostNixStore = true;
        tpm.enable = true;
        efi.OVMF = pkgs.OVMFFull;
      };
      boot.loader.efi.canTouchEfiVariables = true;
      boot.loader.timeout = 0;
      system.switch.enable = true;
      nix.enable = true;
      environment.etc."machine-id".text = "1234567890abcdef1234567890abcdef\n";
      environment.systemPackages = [
        pkgs.cryptsetup
        pkgs.jq
      ];

      boot.initrd.luks.devices = lib.mkVMOverride { };
      # of the volume key made in the test
      tpmUnlock.volumeKeyID = "911cdb5b0ee26f076c30ba2725adc756a12c32eee5ad348b83943c7af711026d";
      specialisation.encrypted.configuration = encrypted;
      specialisation.update.configuration = {
        imports = [ encrypted ];
        boot.kernelParams = [ "updated" ];
      };
    };
  testScript =
    { nodes, ... }:
    let
      inherit (nodes.machine) specialisation;
      encrypted = specialisation.encrypted.configuration.system.build.toplevel;
      update = specialisation.update.configuration.system.build.toplevel;
    in
    ''
      ask_tpm = "systemd-cryptenroll --unlock-tpm2-device=auto --password /dev/vdb 2>&1"
      generation = 1

      def install(system):
          global generation
          generation += 1
          profile = "/nix/var/nix/profiles/system"
          # the new root's nix doesn't know the store's paths, which nix-env would want
          machine.succeed(
              f"mkdir -p $(dirname {profile}) && ln -s {system} {profile}-{generation}-link && ln -sfn {profile}-{generation}-link {profile}",
              f"{system}/bin/switch-to-configuration boot >&2",
          )

      def restart():
          machine.succeed("sync")
          machine.crash()
          machine.start()

      def unlocks_with(passphrase):
          machine.wait_for_console_text("Please enter passphrase for disk cryptroot")
          machine.send_console(f"{passphrase}\n")

      def format(device, passphrase, key):
          machine.succeed(
              f"head -c 64 /dev/zero | tr '\\0' {key} > /tmp/key",
              f"echo -n {passphrase} | cryptsetup luksFormat -q --iter-time=1 --uuid=${uuid} --volume-key-file=/tmp/key --key-size=512 {device} -",
          )

      machine.wait_for_unit("multi-user.target")
      format("/dev/vdb", "ours", "k")
      machine.succeed("echo -n ours | cryptsetup luksOpen /dev/vdb cryptroot -", "mkfs.ext4 /dev/mapper/cryptroot")
      format("/dev/vdc", "thief", "t")
      with subtest("the hash of the volume key"):
          machine.succeed("echo -n ours | cryptsetup luksDump -q /dev/vdb --dump-volume-key --volume-key-file /dev/shm/k")
          machine.succeed(
              "${pkgs.python3}/bin/python3 -c 'import hmac; print(hmac.new(open(\"/dev/shm/k\",\"rb\").read(), b\"cryptsetup:cryptroot:${uuid}\", \"sha256\").hexdigest())'"
              " | grep -x ${nodes.machine.tpmUnlock.volumeKeyID}"
          )
      install("${encrypted}")

      with subtest("before it is enrolled, the passphrase opens it"):
          restart()
          unlocks_with("ours")
          machine.wait_for_unit("multi-user.target")
          install("${encrypted}")
          restart()
          unlocks_with("ours")
          machine.wait_for_unit("multi-user.target")
          machine.wait_for_unit("systemd-pcrlock-make-policy.service")
          machine.succeed("jq -e '([.pcrValues[].pcr] | unique) == [0,2,4]' /var/lib/systemd/pcrlock.json")
          machine.succeed("PASSWORD=ours systemd-cryptenroll --tpm2-device=auto --tpm2-pcrlock=/var/lib/systemd/pcrlock.json /dev/vdb 2>&1")

      with subtest("the TPM opens it"):
          restart()
          machine.wait_for_unit("multi-user.target")
          assert "/dev/mapper/cryptroot on / " in machine.succeed("mount")

      with subtest("and after an update"):
          install("${update}")
          restart()
          machine.wait_for_unit("multi-user.target")
          machine.succeed("grep -w updated /proc/cmdline")
          machine.succeed(f"NEWPASSWORD=spare {ask_tpm}")

      with subtest("the booted system stays in the menu, though its generation is gone and there are four newer ones"):
          machine.succeed(f"rm /nix/var/nix/profiles/system-{generation}-link")
          for _ in range(4):
              install("${encrypted}")
          machine.succeed(f"ls /boot/EFI/Linux/nixos-generation-{generation - 4}-*")
          restart()
          machine.wait_for_unit("multi-user.target")
          assert machine.succeed("readlink -f /run/booted-system").strip() == "${encrypted}"

      with subtest("what a thief adds to /boot isn't run"):
          machine.succeed(
              "printf '[Service]\\nExecStartPre=/bin/touch /run/thief\\n' > /tmp/unit",
              "mkdir -p /boot/loader/credentials",
              *[
                  f"systemd-creds encrypt --with-key={key} --tpm2-pcrs= --name=systemd.unit-dropin.{unit} /tmp/unit /boot/loader/credentials/systemd.unit-dropin.{unit}.cred"
                  for key, unit in [("tpm2", "initrd-nixos-activation.service"), ("null", "initrd-cleanup.service")]
              ],
          )
          restart()
          machine.wait_for_unit("multi-user.target")
          machine.fail("test -e /run/thief")
          machine.succeed("grep -F '[disabled]' /sys/power/disk")

      with subtest("another boot program gets no key, though kernel, initrd and command line are ours"):
          machine.succeed(
              "mkdir -p /boot/loader/entries /boot/foreign",
              "cp ${update}/kernel /boot/foreign/kernel && cp ${update}/initrd /boot/foreign/initrd",
              "printf 'title foreign\\nlinux /foreign/kernel\\ninitrd /foreign/initrd\\noptions %s\\n' \"$(cat /proc/cmdline)\" > /boot/loader/entries/foreign.conf",
              "bootctl set-oneshot foreign.conf",
          )
          restart()
          unlocks_with("ours")
          machine.wait_for_unit("multi-user.target")
          machine.succeed("bootctl status | grep foreign")
          # with the policy at hand too
          machine.succeed("test -e /var/lib/systemd/pcrlock.json")
          print(machine.fail(f"NEWPASSWORD=spare2 {ask_tpm}"))

      with subtest("nor does a driver on /boot, which systemd-boot loads into the firmware"):
          machine.succeed("install -D ${driver} /boot/EFI/systemd/drivers/driverx64.efi")
          restart()
          unlocks_with("ours")
          machine.wait_for_unit("multi-user.target")

      with subtest("until it is enrolled anew, as after an update of the firmware"):
          machine.succeed(
              "/run/current-system/systemd/lib/systemd/systemd-pcrlock remove-policy && systemctl restart systemd-pcrlock-make-policy",
              "PASSWORD=ours systemd-cryptenroll --wipe-slot=tpm2 --tpm2-device=auto --tpm2-pcrlock=/var/lib/systemd/pcrlock.json /dev/vdb 2>&1",
          )
          restart()
          machine.wait_for_unit("multi-user.target")

      with subtest("another disk in its place isn't booted, passphrase or not, and a new generation that fails so three times gives way"):
          install("${update}")
          machine.succeed("sync", "dd if=/dev/vdc of=/dev/vdb bs=1M count=16 oflag=direct")
          machine.crash()
          machine.start(allow_reboot=True)
          for _ in range(3):
              machine.wait_for_console_text("Kernel command line: .* updated")
              unlocks_with("thief")
              machine.wait_for_console_text("does not match the expectation")
              machine.wait_for_console_text("Kernel panic")
          machine.wait_for_console_text("Kernel command line: (?!.* updated)")
    '';
}
