# SearXNG, the agents' `search`.
{
  config,
  lib,
  pkgs,
  ...
}:
{
  options.eridu.web.searxng = lib.mkOption {
    description = "The URL of the agents' SearXNG, on the loopback.";
    type = lib.types.str;
    default =
      let
        inherit (config.services.searx.settings) server;
      in
      "http://${server.bind_address}:${toString server.port}";
    readOnly = true;
  };

  config.services.searx = {
    enable = true;
    environmentFile = "/run/searx-secret.env";
    settings = {
      server = {
        bind_address = "127.0.0.1";
        port = 8888;
      };
      search = {
        formats = [
          "html"
          "json"
        ];
        # an engine that refuses rests for an hour, as after a CAPTCHA
        suspended_times = {
          SearxEngineAccessDenied = 3600;
          SearxEngineTooManyRequests = 3600;
        };
      };
      # Those that answer a program. Bing gives a program irrelevant results; Startpage and Mojeek want a proof of work, Marginalia a key; Qwant, Yahoo and Yep refuse; Wikipedia and Stack Exchange find nothing for queries as long as an agent's.
      use_default_settings.engines.keep_only = [
        "brave"
        "duckduckgo"
        "gmx"
        "google cse"
        "mwmbl"
        "yandex"
      ];
      engines = [
        {
          name = "brave";
          disabled = false;
        }
        {
          name = "gmx";
          disabled = false;
        }
        # its results are good but few
        {
          name = "mwmbl";
          disabled = false;
          weight = 0.2;
        }
        {
          name = "yandex";
          disabled = false;
        }
      ];
      plugins = {
        "searxng_spread.Spread".active = true;
        "searx.plugins.tracker_url_remover.SXNGPlugin".active = true;
      };
    };
  };
  config.systemd.services.searx.environment.PYTHONPATH = pkgs.runCommand "searxng-spread" { } ''
    install -D ${./searxng_spread.py} $out/searxng_spread.py
  '';
  # signs preferences and image-proxy URLs only, so a fresh one each boot is fine
  config.systemd.services.searx-secret = {
    requiredBy = [ "searx-init.service" ];
    before = [ "searx-init.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    path = [ pkgs.openssl ];
    script = ''
      umask 077
      echo "SEARXNG_SECRET=$(openssl rand -hex 32)" > /run/searx-secret.env
    '';
  };
}
