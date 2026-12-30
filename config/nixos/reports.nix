# /data/shared/reports: what Patricia saves for other agents, whose own homes are closed to each other. She alone writes it, and every agent reads it.
let
  shared = "/data/shared";
  directory = "${shared}/reports";
  writers = "reports-writers";
in
{
  users.groups.${writers} = { };
  users.users.patricia.extraGroups = [ writers ];

  # the agents' umask is 0027, which a default ACL overrides
  systemd.tmpfiles.rules = [
    "d ${shared} 0755 root root -"
    "d ${directory} 2770 root ${writers} -"
    "a+ ${directory} - - - - d:u::rwx,d:g::rwx,d:o::---"
    "A+ ${directory} - - - - g:agents:r-X,d:g:agents:r-x"
  ];

  systemd.services.merkavah-v3-patricia.serviceConfig.ReadWritePaths = [ directory ];
}
