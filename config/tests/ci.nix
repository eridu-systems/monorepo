# nixos/ci: what it checks next, with itself for mattock and a stand-in for ci-check that says what it was asked, and passes once a file is there.
{ pkgs }:
let
  check = pkgs.writeShellScript "ci-check" ''
    read -r flake level <<<"$SSH_ORIGINAL_COMMAND"
    echo "''${flake##*rev=} $level" >> /tmp/asked
    until [ -e "/tmp/pass-''${flake##*rev=}" ]; do ${pkgs.coreutils}/bin/sleep 0.2; done
  '';
in
pkgs.testers.runNixOSTest {
  name = "ci";
  nodes.machine =
    { lib, ... }:
    {
      imports = [ ../nixos/ci ];
      users.groups.git-writers = { };
      users.users.ci.useDefaultShell = true;
      environment.systemPackages = [ pkgs.git ];
      networking.hosts."127.0.0.1" = [ "mattock" ];
      programs.ssh.extraConfig = "StrictHostKeyChecking no";
      services.openssh = {
        enable = true;
        authorizedKeysFiles = [ "/etc/ssh/ci-keys" ];
        settings.StrictModes = false;
      };
      systemd.timers.ci.enable = lib.mkForce false;
    };
  testScript = ''
    machine.wait_for_unit("sshd.service")
    machine.succeed(
        "install -d -o ci -g ci /data/ci /data/ci/ssh /data/ci/www /data/git",
        "runuser -u ci -- ssh-keygen -q -t mldsa44-ed25519 -N ''' -f /data/ci/ssh/id_mldsa44_ed25519",
        "echo \"restrict,command=\\\"${check}\\\" $(cat /data/ci/ssh/id_mldsa44_ed25519.pub)\" > /etc/ssh/ci-keys",
        "install -o ci /dev/null /tmp/asked",
        # not a night's
        "touch /data/ci/www/.nightly-$(date +%F)",
    )

    def as_ci(command):
        return machine.succeed(f"runuser -u ci -- env HOME=/tmp GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@a GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@a bash -c '{command}'").strip()

    def commit(name):
        return as_ci(f"cd /data/ci/clone && echo {name} > flake.nix && git add . && git commit -qm {name} && git push -q origin HEAD:main && git rev-parse HEAD")

    def is_live(commit):
        as_ci(f"git -C /data/git/a.git update-ref refs/ci/live {commit}")

    def asked(lines):
        """The checks that it has asked for, once there are so many."""
        machine.wait_until_succeeds(f"[ $(wc -l < /tmp/asked) -ge {len(lines)} ]", timeout=60)
        said = machine.succeed("cat /tmp/asked").splitlines()
        assert said == lines, said

    def passes(commit):
        machine.succeed(f"touch /tmp/pass-{commit}")

    as_ci("git init -q --bare -b main /data/git/a.git && touch /data/git/a.git/git-daemon-export-ok && git clone -q /data/git/a.git /data/ci/clone")

    with subtest("a main line's head is checked, and a check that runs ends whatever comes meanwhile"):
        first = commit("first")
        machine.succeed("systemctl start --no-block ci")
        asked([f"{first} fast"])
        second = commit("second")
        third = commit("third")
        machine.sleep(5)
        passes(first)
        asked([f"{first} fast", f"{third} fast"])

    with subtest("once a commit is live, the newest one that is has a full check, and the main line none"):
        fourth = commit("fourth")
        is_live(second)
        is_live(third)
        passes(third)
        asked([f"{first} fast", f"{third} fast", f"{third} full"])
        machine.wait_until_succeeds("grep ended /data/ci/www/.run", timeout=60)
        assert machine.succeed(f"cut -d' ' -f1,4,5 /data/ci/www/a/{third}.status").strip() == "pass refs/ci/live full"
        machine.fail(f"ls /data/ci/www/a/{fourth}.status")
  '';
}
