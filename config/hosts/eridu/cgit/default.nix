# cgit on git.eridu.systems, for the repos the git daemon exports. It answers the mesh's machines alone, which know it by its address there (nixos/wireguard.nix).
{
  config,
  lib,
  options,
  pkgs,
  ...
}:
let
  vhost = "git.eridu.systems";

  # the pages that run git over a repo's history, of which there is one per commit and file
  historyPages = [
    "blame"
    "commit"
    "diff"
    "log"
    "patch"
    "rawdiff"
    "snapshot"
    "stats"
    "tree"
  ];
  robots = pkgs.writeText "robots.txt" ''
    User-agent: *
    ${lib.concatMapStringsSep "\n" (page: "Disallow: /*/${page}/") historyPages}
  '';

  # cgit's bundled markdown filter prepends a stylesheet of its own
  aboutFilter = pkgs.writeShellApplication {
    name = "cgit-about";
    runtimeInputs = [
      pkgs.cmark-gfm
      pkgs.gnused
    ];
    text = ''
      case "$1" in
        *.md) exec cmark-gfm --extension table --extension strikethrough --extension autolink ;;
        *)
          printf '<pre>'
          sed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g'
          printf '</pre>'
          ;;
      esac
    '';
  };
in
{
  # cgit scans /data/git as a dynamic user, which can't open passwords.git; an empty directory over it
  # keeps the repo unreadable without a scan error per request
  systemd.services.fcgiwrap-nginx.serviceConfig.TemporaryFileSystem = "/data/git/passwords.git:ro";

  services.nginx.virtualHosts.${vhost} = {
    forceSSL = true;
    useACMEHost = "eridu.foo";
    # locked flake inputs, agents' prompts and links elsewhere name git.eridu.foo, and git and curl
    # clients don't all follow redirects
    serverAliases = [
      "git.eridu.foo"
      "private.git.eridu.systems"
    ];
    extraConfig = ''
      allow ${config.networking.wireguardMesh.subnet};
      deny all;
    '';
    locations."= /cgit.css".alias = "${./cgit.css}";
    locations."= /robots.txt".alias = "${robots}";
    # clones have a location of their own, without a limit
    locations."/".extraConfig = ''
      limit_req zone=cgit_client burst=50 nodelay;
      limit_req zone=cgit_history burst=10;
      limit_req_status 429;
    '';
  };
  # A crawl comes from many addresses, so the history pages also share one limit, which leaves cgit's
  # one process time for the others. A request with an empty key isn't counted.
  services.nginx.commonHttpConfig = ''
    map $uri $cgit_history {
      "~^/.+/(${lib.concatStringsSep "|" historyPages})(/|$)" history;
      default "";
    }
    limit_req_zone $binary_remote_addr zone=cgit_client:10m rate=5r/s;
    limit_req_zone $cgit_history zone=cgit_history:32k rate=2r/s;
  '';

  # The cgit module's location for clones has a regular expression without `$`, which gixy refuses.
  # This goes once nixpkgs' nixos/modules/services/networking/cgit.nix anchors it.
  services.nginx.checkConfig.skips = options.services.nginx.checkConfig.skips.default ++ [
    "unanchored_regex"
  ];

  services.cgit.${vhost} = {
    enable = true;
    # the repo list dates a repo by its default branch, which it otherwise takes to be master rather than HEAD
    package = pkgs.cgit.overrideAttrs (old: {
      patches = old.patches or [ ] ++ [ ./idle-from-head.patch ];
    });
    scanPath = "/data/git";
    gitHttpBackend.checkExportOkFiles = true;
    settings = {
      strict-export = "git-daemon-export-ok";
      remove-suffix = true;
      section-from-path = 1;
      clone-url = "https://${vhost}/$CGIT_REPO_URL git://${vhost}/$CGIT_REPO_URL";

      root-title = "eridu.systems";
      root-desc = "";
      logo = "";
      favicon = "";
      footer = "${pkgs.emptyFile}";
      head-include = "${./head.html}";

      readme = [
        ":README.md"
        ":README"
      ];
      about-filter = lib.getExe aboutFilter;

      enable-blame = true;
      enable-follow-links = true;
      enable-log-linecount = true;
      enable-index-owner = false;
      # plain serves files with nosniff, so media in a repo, such as an agent's MSPFA pages show, needs its type
      mimetype-file = "${pkgs.mailcap}/etc/mime.types";
    };
  };
}
