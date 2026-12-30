# nixos/git-ssh.nix: the agents' key clones, pushes and runs the merge runner's git commands on the repositories under
# /data/git, from the networks it allows, and nothing else, passwords.git included.
{ pkgs }:
let
  inherit (import ./login-keys.nix { inherit pkgs; })
    agentKey
    firstKey
    loginKeys
    ;
in
pkgs.testers.runNixOSTest {
  name = "git-ssh";
  node.specialArgs = {
    inherit loginKeys;
  };
  nodes.machine = {
    imports = [ ../nixos/git-ssh.nix ];
    services.gitSSH.enable = true;
    services.gitSSH.from = [ "127.0.0.0/8" ];
    services.openssh.enable = true;
    environment.systemPackages = [
      pkgs.git
      pkgs.netcat
      pkgs.openssh
    ];
    programs.git.enable = true;
    programs.git.config.safe.directory = "/data/git/*";
    users.groups.git-writers = { };
    systemd.tmpfiles.rules = [ "d /data/git 0775 root git-writers -" ];
  };
  testScript = ''
    import shlex

    machine.wait_for_unit("sshd.service")
    machine.succeed("install -m 600 ${agentKey}/key /root/agent && install -m 600 ${firstKey}/key /root/first")
    machine.succeed("git config --global user.name test && git config --global user.email test@example.org")
    for name in ["a", "passwords"]:
        machine.succeed(f"git init -q --bare -b main /data/git/{name}.git && chgrp -R git-writers /data/git/{name}.git && chmod -R g+w /data/git/{name}.git")

    options = "-o BatchMode=yes -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o LogLevel=ERROR -o IdentitiesOnly=yes"

    def ssh(command, key="agent", host="127.0.0.1"):
        return f"ssh {options} -i /root/{key} git@{host} {shlex.quote(command)} 2>&1"

    def git(arguments, key="agent"):
        return f"GIT_SSH_COMMAND='ssh {options} -i /root/{key}' git {arguments} 2>&1"

    with subtest("the agents' key clones and pushes, as any git client does"):
        machine.succeed(git("clone -q git@127.0.0.1:/data/git/a.git /root/a"))
        machine.succeed("cd /root/a && echo 1 > file && git add file && git commit -q -m first")
        machine.succeed("cd /root/a && " + git("push -q origin HEAD:main"))
        assert machine.succeed("git -C /data/git/a.git rev-parse refs/heads/main").strip() == machine.succeed("git -C /root/a rev-parse HEAD").strip()
        machine.succeed(git("ls-remote git@127.0.0.1:/data/git/a.git"))

    with subtest("the merge runner's commands run"):
        machine.succeed("cd /root/a && echo 2 > file && git commit -q -a -m second && " + git("push -q origin HEAD:main"))
        first, head = machine.succeed("git -C /root/a rev-parse HEAD~1 HEAD").split()
        assert machine.succeed(ssh("git -C /data/git/a.git rev-parse refs/heads/main")).strip() == head
        machine.succeed(ssh(f"'git' '-C' '/data/git/a.git' 'merge-base' '--is-ancestor' '{first}' '{head}'"))
        machine.fail(ssh(f"git -C /data/git/a.git merge-base --is-ancestor {head} {first}"))
        for commits in [f"{first}..{head}", f"{head}~1..{head}"]:
            assert machine.succeed(ssh(f"git -C /data/git/a.git log --format=%an {commits} -- file")).strip() == "test"
        machine.succeed(ssh(f"git -C /data/git/a.git update-ref refs/ci/live {head}"))
        assert machine.succeed("git -C /data/git/a.git rev-parse refs/ci/live").strip() == head

    with subtest("no other arguments of theirs do, such as those that write a file"):
        machine.fail(ssh(f"git -C /data/git/a.git log --format=%an --output=/data/git/a.git/written {first}..{head} --"))
        machine.fail(ssh(f"git -C /data/git/a.git log --output=/data/git/a.git/written {first}..{head} --"))
        machine.fail(ssh(f"git -C /data/git/a.git log --format=%an --output=/data/git/a.git/written..{head} --"))
        machine.fail("test -e /data/git/a.git/written")
        machine.fail(ssh(f"git -C /data/git/a.git update-ref refs/heads/main {first}"))
        machine.fail(ssh(f"git -C /data/git/a.git show {head}"))
        assert machine.succeed("git -C /data/git/a.git rev-parse refs/heads/main").strip() == head

    with subtest("a login starts no user manager, which a switch would race with as it stops"):
        machine.fail("journalctl --quiet --grep . --unit=\"user@$(id -u git).service\" --unit=\"user-runtime-dir@$(id -u git).service\"")

    with subtest("nothing else runs, and nothing outside the repositories or in passwords.git"):
        machine.fail(ssh("id"))
        machine.fail(ssh("git -C /data/git/a.git config user.name x"))
        machine.fail(ssh("git -C /data/git/a.git gc"))
        machine.fail(ssh("git -C /data/git/a.git rev-parse refs/heads/main; id"))
        machine.fail(ssh("git -C /data/git/passwords.git rev-parse refs/heads/main"))
        machine.fail(ssh("git -C /data/git/a.git/../passwords.git rev-parse refs/heads/main"))
        machine.fail(ssh("git -C /etc rev-parse refs/heads/main"))
        machine.fail(ssh("git -C /data/gitx rev-parse refs/heads/main"))
        machine.fail(git("clone git@127.0.0.1:/data/git/passwords.git /root/p"))
        machine.fail(git("ls-remote git@127.0.0.1:/data/git/../../etc"))
        machine.fail(ssh("sh"))
        machine.succeed(f"ssh {options} -i /root/agent -f -N -L 9000:127.0.0.1:22 git@127.0.0.1 2>&1")
        machine.fail("echo | timeout 10 nc -w 5 127.0.0.1 9000 | grep -q SSH-")
        machine.fail(f"ssh {options} -i /root/agent -tt git@127.0.0.1 2>&1 < /dev/null")

    with subtest("another key doesn't log in, and the agents' key doesn't from a network that isn't allowed"):
        machine.fail(ssh("git -C /data/git/a.git rev-parse refs/heads/main", key="first"))
        address = machine.succeed("ip -4 -o addr show eth1 | awk '{print $4}' | cut -d/ -f1").strip()
        machine.fail(ssh("git -C /data/git/a.git rev-parse refs/heads/main", host=address))
  '';
}
