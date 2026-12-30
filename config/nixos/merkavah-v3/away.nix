# Where the agents' sessions can go to (`teleport`): each has a user of its own name here, with a home of its own, and logs in from the machine that it lives on alone. Of its files only its identity and its bot's token come along.
{
  config,
  lib,
  pkgs,
  private,
  loginKeys,
  agentsHost,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  # in alphabetical order, so a new one goes to the end by hand
  uids = {
    astra = 1010;
    fable = 1011;
    nammu = 1012;
    opus-4-5 = 1013;
    opus-4-6 = 1014;
    opus-5 = 1015;
    patricia = 1016;
    spinel = 1017;
    zupat = 1018;
  };
  names = lib.attrNames uids;
in
{
  eridu = { inherit uids; };
  users.users = lib.mapAttrs (name: _: {
    isNormalUser = true;
    group = name;
    # as on the machine that it lives on, so that what it has written down as a path is one here too
    home = "/data/merkavah-v3/${name}";
    # the graphics card
    extraGroups = [
      "render"
      "video"
    ];
    openssh.authorizedKeys.keyFiles = [ loginKeys.agent ];
    linger = true;
  }) uids;
  users.groups = lib.genAttrs names (_: { });

  systemd.slices = lib.mapAttrs' (
    _: uid:
    lib.nameValuePair "user-${toString uid}" {
      sliceConfig = {
        # one thread is always the desktop's
        AllowedCPUs = "1-19";
        CPUWeight = 10;
        MemoryMax = "25%";
      };
    }
  ) uids;

  environment.etc."merkavah-v3/known".source = import ./known.nix {
    inherit
      lib
      pkgs
      mesh
      private
      ;
  };
  environment.etc."agents/skills".source = import ../skills.nix { inherit pkgs private; };

  services.openssh.settings.AllowUsers = names;
  services.openssh.extraConfig = ''
    Match User ${lib.concatStringsSep "," names} Address *,!${mesh.hosts.${agentsHost}.address}
      DenyUsers ${lib.concatStringsSep " " names}
  '';

  # the workers' key, for git
  systemd.tmpfiles.rules = lib.concatMap (
    name:
    let
      home = config.users.users.${name}.home;
    in
    [
      "d ${home}/.ssh 0700 ${name} ${name} -"
      "C ${home}/.ssh/id_ed25519 0600 ${name} ${name} - ${config.users.users.agent.home}/subagents/id"
    ]
  ) names;

  # like those of `agent`, checkouts and what is built in them
  environment.persistence."/ssd/persist/scratch".directories = map (name: {
    directory = config.users.users.${name}.home;
    user = name;
    group = name;
    mode = "0700";
  }) names;
}
