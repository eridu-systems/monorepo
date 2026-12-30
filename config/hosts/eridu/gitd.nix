# git:// on the mesh for the repositories under /data/git, and git's settings for it and cgit
{ config, ... }:
{
  programs.git.enable = true;
  programs.git.config = {
    # the daemon and cgit run as their own users, but the repos are owned by the operator
    safe.directory = "/data/git/*";
    # flake locks pin commits that stop being branch tips
    uploadpack.allowReachableSHA1InWant = true;
  };

  services.gitDaemon.enable = true;
  # the mesh's address alone, so that more than the firewall keeps the repositories from others
  services.gitDaemon.listenAddress = config.networking.wireguardMesh.address;
  systemd.services.git-daemon = {
    after = [ "wireguard-wg0.service" ];
    serviceConfig.Restart = "on-failure";
    serviceConfig.RestartSec = 5;
  };
  networking.firewall.interfaces.wg0.allowedTCPPorts = [ 9418 ];
  services.gitDaemon.options = "--base-path=/data/git --informative-errors -- /data/git";
}
