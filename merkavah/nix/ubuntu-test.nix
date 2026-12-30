# What a stranger does (./stranger-test.nix, ./stranger-window-test.nix), on Ubuntu's own systemd and AppArmor, which don't confine as NixOS's do: a cloud image, whose cloud-init runs a script of ./ubuntu-test. What that puts into /pictures is in the output.
{
  lib,
  runCommand,
  fetchurl,
  pkgs,
  python3,
  qemu_kvm,
  site,
}:
{
  # its image: a path on Ubuntu's server, and the hash
  release,
  sha256,
  script,
  # packages whose programs are on the PATH there
  programs ? [ ],
}:
let
  image = fetchurl {
    url = "https://cloud-images.ubuntu.com/releases/${release}";
    inherit sha256;
  };
  person = import ./stranger-test pkgs;
  # this machine, as the VM sees it
  host = "http://10.0.2.2:8517";
in
runCommand "merkavah-${lib.removeSuffix ".sh" (baseNameOf script)}"
  {
    nativeBuildInputs = [
      python3
      qemu_kvm
    ];
    # nixos-test has the build hook wait until there is memory for a VM (../../config/nixos/build-budget.nix)
    requiredSystemFeatures = [
      "kvm"
      "nixos-test"
    ];
    exportReferencesGraph = lib.concatLists (
      lib.imap0 (number: package: [
        "closure-${toString number}"
        package
      ]) programs
    );
  }
  ''
    mkdir served $out
    ln -s ${site host}/* served/
    # with all that it loads, as nothing there is of the store
    mkdir dialogue
    cp $(${lib.getBin pkgs.stdenv.cc.libc}/bin/ldd ${lib.getExe person.dialogue} | grep -Po "=> \K/nix/store/[^ ]*") ${lib.getExe person.dialogue} dialogue/
    printf "#!/bin/sh\nexec /dialogue/ld-linux-x86-64.so.2 --library-path /dialogue /dialogue/dialogue \"\$@\"\n" > dialogue/run
    chmod +x dialogue/run
    tar cf served/dialogue.tar dialogue
    touch served/meta-data
    # the same as another version, which has another name
    mkdir unpacked served/later
    tar xf ${site host}/merkavah-*.tar -C unpacked
    touch unpacked/later
    tar cf later.tar -C unpacked .
    old=$(basename ${site host}/merkavah-*.tar .tar | cut -d- -f2)
    hash=$(sha256sum later.tar | cut -d' ' -f1)
    new=$(echo $hash | cut -c1-12)
    mv later.tar served/later/merkavah-$new.tar
    sed "s/$old[0-9a-f]\{52\}/$hash/; s/$old/$new/g; s|${host}|${host}/later|g" ${site host}/install > served/later/install
    ${lib.optionalString (
      programs != [ ]
    ) "tar cf served/desktop.tar $(cat closure-* | grep '^/nix/store/' | sort -u)"}
    substitute ${script} served/user-data --subst-var-by host ${host} --subst-var-by path "${lib.makeBinPath programs}"
    python3 -m http.server --bind 127.0.0.1 --directory served 8517 2> /dev/null &
    ${lib.getExe person.api} 2> /dev/null &
    qemu-img create -q -f qcow2 -F qcow2 -b ${image} disk 16G
    truncate -s 50M pictures
    timeout 1800 qemu-system-x86_64 -enable-kvm -cpu host -smp 4 -m 4096 -display none -serial stdio -no-reboot \
      -drive file=disk,if=virtio -drive file=pictures,format=raw,if=virtio -nic user,model=virtio -smbios 'type=1,serial=ds=nocloud;s=${host}/' < /dev/null | tee log
    tar xf pictures -C $out || true
    grep -q '^ALL IS WELL' log
  ''
