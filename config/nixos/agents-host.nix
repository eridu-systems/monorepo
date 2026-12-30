# What the machine that the agents run on has, `agentsHost` in outputs.nix: merkavah, the services that the agents call, and
# their way to eridu and the operator's machines.
{
  config,
  lib,
  agentsHost,
  private,
  ...
}:
{
  imports = [
    ./scintilla
    ./merkavah-v3
    ./colab
    ./merge-runner
    ./publish
    ./board.nix
    ./feedback
    ./logins-client.nix
    ./searxng.nix
    ./web-browser.nix
    ./computer.nix
    ./secrets
    ./relayer.nix
    ./reports.nix
    ./disk-alarm.nix
    ./refusals-alarm.nix
    ./agents-oom.nix
  ]
  ++ lib.optionals (agentsHost != "eridu") [
    ./repository-mirror.nix
    ./published-git.nix
    {
      eridu.deploy.first = "eridu";
      eridu.deploy.follower = "mattock";
    }
  ];

  # who may use what the agents share: the browser that draws pages, the reports
  users.groups.agents = { };

  eridu.agentsMemory = {
    max = "11500M";
    swap = "4G";
  };
  # Patricia dispatches the others' work
  eridu.agentsOOM.omit = [ "merkavah-v3-patricia" ];

  services.relayer = {
    enable = true;
    accounts = private.relayerAccounts;
  };
  # relayer's agy: its HOME, which holds the Gemini login
  environment.persistence."/persist".directories = [
    {
      directory = "/var/lib/relayer/agy";
      user = "relayer";
      group = "relayer";
      mode = "0700";
    }
  ];
}
