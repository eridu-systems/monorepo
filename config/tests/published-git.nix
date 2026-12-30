# The agents' public repositories on ur (nixos/published-git.nix) come to eridu (hosts/eridu/agents-git.nix), which serves them, with what isn't public left out.
{ pkgs }:
let
  inherit (import ./login-keys.nix { inherit pkgs; }) agentKey;
  certificate = pkgs.runCommand "certificate" { nativeBuildInputs = [ pkgs.openssl ]; } ''
    mkdir $out
    openssl req -x509 -newkey rsa:2048 -nodes -days 36500 -subj /CN=git.eridu.systems -keyout $out/key.pem -out $out/cert.pem
  '';
  mesh =
    { config, lib, ... }:
    {
      config._module.args.agentsHost = "ur";
      options.networking.wireguardMesh = {
        subnet = lib.mkOption { default = "192.168.1.0/24"; };
        address = lib.mkOption { default = config.networking.primaryIPAddress; };
        hosts = lib.mkOption { default.ur.address = "*"; };
        hostKeys = lib.mkOption { default.ur.mldsa44-ed25519 = builtins.readFile "${agentKey}/key.pub"; };
      };
    };
in
pkgs.testers.runNixOSTest {
  name = "published-git";
  node.specialArgs.username = "ada";
  nodes.ur =
    { lib, nodes, ... }:
    {
      imports = [ ../nixos/published-git.nix ];
      options.eridu.agentPrograms = lib.mkOption { default.fable = { }; };
      config = {
        users.users.fable = {
          isSystemUser = true;
          group = "fable";
          home = "/home/fable";
          createHome = true;
        };
        users.groups.fable = { };
        # the parts of merkavah-v3/default.nix's unit that decide what an agent may write
        systemd.services.merkavah-v3-fable = {
          path = [ pkgs.git ];
          script = "git init -q --bare -b main git/tale.git && touch git/tale.git/git-daemon-export-ok";
          serviceConfig = {
            Type = "oneshot";
            User = "fable";
            WorkingDirectory = "/home/fable";
            UMask = "0027";
            ProtectSystem = "strict";
            ReadWritePaths = [ "/home/fable" ];
          };
        };
        programs.ssh.extraConfig = "StrictHostKeyChecking no";
        programs.git.enable = true;
        programs.git.config = {
          http.sslVerify = false;
          user.name = "test";
          user.email = "test@example.org";
        };
        networking.hosts.${nodes.eridu.networking.primaryIPAddress} = [
          "git.eridu.systems"
          "private.git.eridu.systems"
        ];
      };
    };
  nodes.eridu =
    { lib, ... }:
    {
      imports = [
        mesh
        ../hosts/eridu/agents-git.nix
        ../hosts/eridu/cgit
        ../hosts/eridu/public-git.nix
        ../hosts/eridu/operator-git.nix
        ../hosts/eridu/gitd.nix
      ];
      services.openssh.enable = true;
      services.publicGit.key = builtins.readFile "${agentKey}/key.pub";
      users.users.ada.isNormalUser = true;
      services.nginx.virtualHosts = lib.genAttrs [ "git.eridu.systems" "private.git.eridu.systems" ] (_: {
        useACMEHost = lib.mkForce null;
        sslCertificate = "${certificate}/cert.pem";
        sslCertificateKey = "${certificate}/key.pem";
      });
      programs.git.config.http.sslVerify = false;
      networking.firewall.allowedTCPPorts = [
        443
        9418
      ];
      systemd.tmpfiles.rules = [ "d /data/git 0755 root root -" ];
    };
  testScript = ''
    start_all()
    eridu.wait_for_unit("sshd.service")
    eridu.wait_for_unit("nginx.service")
    eridu.wait_for_unit("git-daemon.service")
    ur.wait_for_unit("multi-user.target")
    ur.succeed("install -D -m 600 ${agentKey}/key /etc/ssh/ssh_host_mldsa44_ed25519_key")
    agents = "/data/published-git"
    publish = "systemctl start publish-git.service"

    def repository(path):
        ur.succeed(f"git init -q --bare -b main {path} && git -C {path} commit-tree -m first $(git -C {path} mktree < /dev/null) | xargs git -C {path} update-ref refs/heads/main && touch {path}/git-daemon-export-ok")

    for name in ["konuz", "hivoh", "eridu.git"]:
        ur.succeed(f"mkdir -p {agents}/{name}/git")
        repository(f"{agents}/{name}/git/page.git")
    repository(f"{agents}/hivoh/git/other.git")
    repository(f"{agents}/hivoh/git/a*.git")
    ur.succeed(f"ln -s /data/closed/ended/git {agents}/ended")
    ur.succeed(f"git init -q {agents}/hivoh/git/clone && git init -q --bare {agents}/hivoh/git/ab.git")
    ur.succeed(f"echo secret > {agents}/konuz/secret && ln -s {agents}/konuz/secret {agents}/konuz/git/page.git/link")
    eridu.succeed("mkdir -p /data/git/eridu.git && echo ours > /data/git/eridu.git/HEAD")

    with subtest("each agent's repositories are among the operator's, whose own stay"):
        ur.succeed(publish)
        eridu.wait_until_succeeds("test -e /data/git/konuz/page.git/HEAD && test -e /data/git/hivoh/page.git/HEAD")
        eridu.succeed("grep -x ours /data/git/eridu.git/HEAD")

    with subtest("so are those of an agent whose home is closed"):
        ur.succeed(f"systemctl start merkavah-v3-fable.service && {publish}")
        assert ur.succeed("stat -c %a /home/fable").strip() == "700"
        eridu.wait_until_succeeds("grep main /data/git/fable/tale.git/HEAD")

    with subtest("the publisher's key writes the public repository, and reaches nothing else"):
        ur.succeed("git init -q -b main /tmp/monorepo && git -C /tmp/monorepo commit -q --allow-empty -m public")
        ssh = "GIT_SSH_COMMAND='ssh -i /etc/ssh/ssh_host_mldsa44_ed25519_key'"
        ur.succeed(f"{ssh} git -C /tmp/monorepo push -q public-git@eridu:/data/public-git/monorepo.git main")
        ur.fail(f"{ssh} git ls-remote public-git@eridu:/data/git/konuz/page.git")
        ur.fail("ssh -i /etc/ssh/ssh_host_mldsa44_ed25519_key public-git@eridu id")

    with subtest("a machine outside the mesh gets the public repository, and no page and no clone of another"):
        outside = "--path-as-is --resolve git.eridu.systems:443:127.0.0.1 --resolve private.git.eridu.systems:443:127.0.0.1"
        for path in ["", "cgit.css", "konuz/page/", "konuz/page/info/refs?service=git-upload-pack"]:
            code = eridu.succeed(f"curl -sk -o /dev/null -w '%{{http_code}}' {outside} 'https://private.git.eridu.systems/{path}'")
            assert code == "403", (path, code)
        for path in ["konuz/page/", "konuz/page/info/refs?service=git-upload-pack", "eridu/", "../git/konuz/page/", "..%2f..%2fgit/konuz/page.git/HEAD"]:
            code = eridu.succeed(f"curl -sk -o /dev/null -w '%{{http_code}}' {outside} 'https://git.eridu.systems/{path}'")
            assert code in ["400", "403", "404"], (path, code)
        index = eridu.succeed(f"curl -sfk {outside} https://git.eridu.systems/")
        assert "monorepo" in index and "konuz" not in index, index
        eridu.succeed(f"curl -sfk {outside} https://git.eridu.systems/monorepo/ | grep -w public")
        ur.succeed("git clone -q https://git.eridu.systems/monorepo /tmp/public && git -C /tmp/public log --format=%s | grep -x public")
        eridu.fail("nsenter --target $(systemctl show --value --property MainPID fcgiwrap-cgit-git.eridu.systems.service) --mount ls /data/git")

    with subtest("the mesh's machines clone them"):
        for url in ["https://private.git.eridu.systems/konuz/page", "git://private.git.eridu.systems/konuz/page"]:
            ur.succeed(f"rm -rf /tmp/clone && git clone -q {url} /tmp/clone 2>&1 && git -C /tmp/clone log --format=%s | grep -x first")

    with subtest("the operator's repositories are served from their owner's home, which stays closed, at the URLs they had"):
        eridu.succeed("git init -q --bare -b main /data/git/old.git && cd /data/git/old.git && git -c user.name=test -c user.email=test@example.org commit-tree -m old $(git mktree < /dev/null) | xargs git update-ref refs/heads/main && touch git-daemon-export-ok && chown -R ada:users .")
        eridu.succeed("mv /data/git/old.git /home/ada/git/ && ln -sfn /data/ada-git/old.git /data/git/old.git")
        eridu.succeed("su ada -c 'git init -q --bare ~/git/new.git'")
        eridu.wait_until_succeeds("test -e /data/git/new.git/HEAD", timeout=60)
        assert eridu.succeed("stat -c %a /home/ada").strip() == "700"
        for url in ["https://private.git.eridu.systems/old", "git://private.git.eridu.systems/old"]:
            ur.succeed(f"rm -rf /tmp/clone && git clone -q {url} /tmp/clone 2>&1 && git -C /tmp/clone log --format=%s | grep -x old")
        ur.succeed("curl -sfk https://private.git.eridu.systems/ | grep '/old/' && curl -sfk https://private.git.eridu.systems/old/ | grep -w old")

    with subtest("crawlers are kept off the history pages, whose limit leaves the others and clones alone"):
        page = "https://private.git.eridu.systems/konuz/page"
        robots = ur.succeed("curl -sfk https://private.git.eridu.systems/robots.txt").splitlines()
        assert robots[0] == "User-agent: *" and "Disallow: /*/log/" in robots, robots
        codes = ur.succeed(f"seq 30 | xargs -P 30 -I {{}} curl -sk -o /dev/null -w '%{{http_code}}\\n' {page}/log/").split()
        assert set(codes) == {"200", "429"}, codes
        ur.succeed(f"curl -sfk {page}/ && git ls-remote {page}")

    with subtest("one client's requests are limited"):
        codes = ur.succeed(f"seq 100 | xargs -P 100 -I {{}} curl -sk -o /dev/null -w '%{{http_code}}\\n' {page}/").split()
        assert set(codes) == {"200", "429"}, codes
        ur.succeed(f"git ls-remote {page}")

    with subtest("a repository that isn't public, and a link out of one that is, stay behind"):
        assert eridu.succeed("ls /data/git/hivoh/").split() == ["a*.git", "other.git", "page.git"]
        eridu.fail("test -L /data/git/konuz/page.git/link")

    with subtest("what an agent deletes or makes private goes, whatever can't be read elsewhere, which fails the unit"):
        ur.succeed(f"install -d -m 700 {agents}/konuz/git/page.git/private")
        ur.succeed(f"rm -r {agents}/hivoh/git/page.git && rm {agents}/hivoh/git/other.git/git-daemon-export-ok")
        ur.fail(publish)
        assert eridu.succeed("ls /data/git/hivoh/").split() == ["a*.git"]
        ur.succeed(f"rmdir {agents}/konuz/git/page.git/private && {publish}")

    with subtest("ur's key does nothing else"):
        ur.fail("ssh -i /etc/ssh/ssh_host_mldsa44_ed25519_key agents-git@eridu id")
  '';
}
