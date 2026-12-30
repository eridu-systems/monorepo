# The users that agents log in to this machine's sshd as, from the machine they run on (`agentsHost` in outputs.nix) alone: `agent`,
# which has no privileges, and `sudoer`, who has sudo and whom those few share who may, with a key each: sshd's log
# says which key logged in.
{
  config,
  lib,
  pkgs,
  loginKeys,
  agentsHost,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  # on the agents' own machine it would be a way out of their sandbox
  agentEnters =
    !lib.elem me [
      agentsHost
      mesh.hub
    ];

  # what an agent needs on another machine
  tools = with pkgs; [
    tmux
    rsync
    jq
    python3
    sqlite
    binutils # strings
    stress-ng
    # survive [systemd-run options] COMMAND... runs a command as a user unit, which outlives the connection; survivors is systemctl --user, for `survivors stop UNIT`
    (writeShellScriptBin "survive" ''
      exec systemd-run --user --collect "$@"
    '')
    (writeShellScriptBin "survivors" ''
      exec systemctl --user "$@"
    '')
  ];
in
{
  imports = [ ./build-budget.nix ];

  config = lib.mkMerge [
    {
      users.users.sudoer = {
        isNormalUser = true;
        description = "the agents who have sudo";
        # so that nothing of the agents' is theirs by group
        group = "sudoer";
        packages = tools;
        openssh.authorizedKeys.keyFiles = [ loginKeys.sudoer ];
        # A user manager that starts and stops with each login fails a switch that finds it stopping.
        linger = true;
      };
      users.groups.sudoer = { };

      # Every command they run as root is in the journal, with its exit status, under the tag sudo
      security.sudo.extraRules = [
        {
          users = [ "sudoer" ];
          commands = [
            {
              command = "ALL";
              options = [ "NOPASSWD" ];
            }
          ];
        }
      ];
      security.sudo.extraConfig = ''
        Defaults:sudoer log_exit_status
      '';

      # the agents share an address, so one's failed logins would have sshd refuse the others, CI and the builds
      # and so do all who come through eridu's stunnel, which are the loopback's
      services.openssh.settings.PerSourcePenaltyExemptList = "${mesh.subnet},127.0.0.1,::1";
      services.openssh.extraConfig = ''
        Match User agent,sudoer Address *,!${mesh.hosts.${agentsHost}.address}
          DenyUsers agent sudoer

        Match User agent,sudoer
          ClientAliveInterval 15
          ClientAliveCountMax 3
      '';
    }
    # the hub's sshd has no AllowUsers: one name in it would shut everyone else out
    (lib.mkIf (me != mesh.hub) {
      services.openssh.settings.AllowUsers = [
        "agent"
        "sudoer"
      ];
      # logins under way at once, which a dozen agents' test runs exceed at the default 10
      services.openssh.settings.MaxStartups = 100;
    })
    (lib.mkIf agentEnters {
      users.users.agent = {
        isNormalUser = true;
        description = "the agents";
        packages = tools;
        openssh.authorizedKeys.keyFiles = [ loginKeys.agent ];
        # keeps a user manager running, where `survive` starts what must outlive a connection
        linger = true;
      };
      # what a session started ends with it, but for `survive`
      services.logind.settings.Login = {
        KillUserProcesses = true;
        KillOnlyUsers = "agent";
      };
      # a switch reloads it (reloadIfChanged), which NixOS doesn't have it do for its settings
      systemd.services.systemd-logind.restartTriggers = [
        config.environment.etc."systemd/logind.conf".source
      ];
    })
    # where build-budget.nix can't name the agents' slice, the machine is asked for the uid
    (lib.mkIf (agentEnters && !(config.eridu.uids ? agent)) {
      systemd.services.agent-limits = {
        description = "limit the memory and CPU of the agents' logins";
        wantedBy = [ "multi-user.target" ];
        serviceConfig.Type = "oneshot";
        serviceConfig.RemainAfterExit = true;
        script = ''
          systemctl set-property --runtime "user-$(id -u agent).slice" CPUWeight=10 MemoryMax=50% MemorySwapMax=4G
        '';
      };
    })
  ];
}
