# ur's /persist, which it snapshots hourly, and mattock's copies of those snapshots, which it pulls when it is on: nothing on ur can delete them.
{
  config,
  lib,
  ...
}:
let
  mesh = config.networking.wireguardMesh;
  me = config.networking.hostName;
  snapshots = ".btrbk";
  copies = "/ssd/persist/scratch/btrbk/ur";
in
{
  config = lib.mkMerge [
    (lib.mkIf (me == "ur") {
      systemd.tmpfiles.rules = [ "v /persist/${snapshots} 0700 root root -" ];
      services.btrbk = {
        instances.snapshots = {
          onCalendar = "hourly";
          settings = {
            snapshot_preserve_min = "2d";
            snapshot_preserve = "7d";
            subvolume."/persist".snapshot_dir = "/persist/${snapshots}";
          };
        };
        sshAccess = [
          {
            key = mesh.hostKey.mattock;
            roles = [
              "source"
              "info"
              "send"
            ];
          }
        ];
      };
      services.openssh.settings.AllowUsers = [ "btrbk@${mesh.hosts.mattock.address}" ];
    })
    (lib.mkIf (me == "mattock") {
      systemd.tmpfiles.rules = [ "d ${copies} 0700 root root -" ];
      services.btrbk.instances.ur = {
        onCalendar = "hourly";
        settings = {
          ssh_user = "btrbk";
          ssh_identity = "/run/credentials/btrbk-ur.service/key";
          snapshot_create = "no";
          snapshot_preserve_min = "all";
          target_preserve_min = "latest";
          target_preserve = "7d 4w";
          volume."ssh://ur/persist" = {
            snapshot_dir = snapshots;
            target = copies;
            subvolume.".".snapshot_name = "persist";
          };
        };
      };
      systemd.services.btrbk-ur.serviceConfig.LoadCredential =
        "key:/etc/ssh/ssh_host_mldsa44_ed25519_key";
    })
  ];
}
