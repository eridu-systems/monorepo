# cryptroot is opened by the TPM without a passphrase, if firmware and boot are what the last switch foresaw. Otherwise the initrd asks for the passphrase at the console, for as long as it takes.
#
# PCR 0 is the firmware, 2 the drivers it loads (from cards, and systemd-boot's from /boot), and 4 the programs it starts, so another boot medium changes it.
# Lanzaboote's stub, one of these, refuses a kernel or an initrd but its own, so PCR 4 covers them and the command line too, without Secure Boot.
#
# Once booted with this, and with no older generation left in the menu, which would open the disk without the defences below: systemd-cryptenroll --tpm2-device=auto --tpm2-pcrlock=/var/lib/systemd/pcrlock.json DEVICE
# Each switch foresees the next boot, whatever it updates. After an update of the firmware or another graphics card:
#   /run/current-system/systemd/lib/systemd/systemd-pcrlock remove-policy && systemctl restart systemd-pcrlock-make-policy
# and enroll again, with --wipe-slot=tpm2.
{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [ ./boot-fallback.nix ];

  options.tpmUnlock.volumeKeyID = lib.mkOption {
    description = ''
      The hash of cryptroot's volume key, which is public. Without it the initrd would open and boot any disk put in this one's place, and that could ask the TPM for the key.
      It is the HMAC-SHA256 by the key of `cryptsetup:cryptroot:UUID`.
    '';
    type = lib.types.strMatching "[0-9a-f]{64}";
  };

  config = {
    boot.loader.systemd-boot.enable = lib.mkForce false;
    boot.lanzaboote = {
      enable = true;
      allowUnsigned = true;
      pkiBundle = "/var/empty";
      # the most that a policy can hold
      configurationLimit = 4;
      bootCounting.initialTries = 3;
      measuredBoot.enable = true;
      measuredBoot.pcrs = [
        0
        2
        4
      ];
    };
    system.build.installBootLoader = lib.mkForce (
      pkgs.writeShellScript "install-lanzaboote" ''
        set -e
        export PATH=${pkgs.coreutils}/bin:${pkgs.gnused}/bin
        # Lanzaboote keeps the booted generation in the menu while it is one of the profile's, which garbage collection may have ended
        entry=/sys/firmware/efi/efivars/LoaderEntrySelected-4a67b082-0a4c-41cf-b6c7-440b29bb8c4f
        if [ -e "$entry" ]; then
          number=$(tail -c +5 "$entry" | tr -d '\0' | sed -n 's/^nixos-generation-\([0-9]*\)-.*/\1/p')
          link=/nix/var/nix/profiles/system-$number-link
          if [ -n "$number" ] && [ ! -e "$link" ]; then ln -sfn "$(readlink -f /run/booted-system)" "$link"; fi
        fi
        ${config.boot.loader.external.installHook} "$@"
        # systemd-boot's own entries, whose kernels Lanzaboote has removed
        rm -f ${config.boot.loader.efi.efiSysMountPoint}/loader/entries/nixos-*.conf
      ''
    );
    systemd.services.systemd-pcrlock-firmware-code.unitConfig.RequiresMountsFor =
      config.boot.lanzaboote.measuredBoot.pcrlockDirectory;

    boot.initrd.luks.devices.cryptroot.crypttabExtraOpts = [
      "tpm2-device=auto"
      "fixate-volume-key=${config.tpmUnlock.volumeKeyID}"
    ];

    # What a thief can add without changing these PCRs, and systemd would act on
    boot.kernelParams = [
      # credentials on /boot can hold units; encrypted for this TPM they count as ours, though whoever has the machine can encrypt some
      "systemd.import_credentials=no"
      # an EFI variable names the disk to resume from
      "nohibernate"
      # partitions are used by their type, as swap for example
      "systemd.gpt_auto=no"
    ];
    # so the one credential that is needed is fetched by hand. The TPM holds the policy's hash, so a forged one opens nothing
    boot.initrd.systemd = {
      extraBin.systemd-creds = "${config.boot.initrd.systemd.package}/bin/systemd-creds";
      services.pcrlock-policy = {
        description = "fetch the TPM policy that the last switch left on /boot";
        wantedBy = [ "systemd-cryptsetup@cryptroot.service" ];
        before = [ "systemd-cryptsetup@cryptroot.service" ];
        unitConfig.DefaultDependencies = false;
        unitConfig.ConditionPathExistsGlob = "/.extra/global_credentials/pcrlock.*.cred";
        serviceConfig.Type = "oneshot";
        serviceConfig.RemainAfterExit = true;
        script = ''
          systemd-creds decrypt --allow-null --name= /.extra/global_credentials/pcrlock.*.cred /run/systemd/pcrlock.json
        '';
      };
    };
  };
}
