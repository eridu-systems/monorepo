# nixos/searxng_spread.py in a SearXNG whose engines are a local stand-in's: `first` refuses, and `last` is only for when `second` finds nothing.
{ pkgs }:
let
  settings = (pkgs.formats.json { }).generate "settings.yml" {
    use_default_settings.engines.keep_only = [ ];
    server = {
      bind_address = "127.0.0.1";
      port = 8888;
      secret_key = "canary";
    };
    search.formats = [ "json" ];
    plugins."searxng_spread.Spread".active = true;
    engines =
      map
        (engine: {
          inherit (engine) name weight;
          engine = "json_engine";
          shortcut = engine.name;
          categories = "general";
          enable_http = true;
          search_url = "http://127.0.0.1:8000/${engine.name}?q={query}";
          results_query = "results";
          url_query = "url";
          title_query = "title";
          content_query = "title";
        })
        [
          {
            name = "first";
            weight = 1000000000000;
          }
          {
            name = "second";
            weight = 1000000;
          }
          {
            name = "last";
            weight = 1;
          }
        ];
  };
  check = pkgs.writers.writePython3 "check" { flakeIgnore = [ "E501" ]; } ''
    import collections
    import http.server
    import json
    import subprocess
    import threading
    import time
    import urllib.error
    import urllib.parse
    import urllib.request

    asked = collections.Counter()


    class Engines(http.server.BaseHTTPRequestHandler):
        def do_GET(self):
            url = urllib.parse.urlparse(self.path)
            name, query = url.path[1:], urllib.parse.parse_qs(url.query)["q"][0]
            asked[name] += 1
            found = [{"url": f"https://{name}.example/", "title": name}] if name == "last" or query != "obscure" else []
            self.send_response(429 if name == "first" else 200)
            self.end_headers()
            self.wfile.write(json.dumps({"results": found}).encode())


    def search(**parameters):
        url = "http://127.0.0.1:8888/search?" + urllib.parse.urlencode({"format": "json", **parameters})
        answer = json.load(urllib.request.urlopen(url))
        print(parameters, answer, asked, flush=True)
        return [result["title"] for result in answer["results"]], [engine for engine, _ in answer["unresponsive_engines"]]


    def started():
        try:
            return urllib.request.urlopen("http://127.0.0.1:8888/healthz").status == 200
        except urllib.error.URLError:
            return False


    threading.Thread(target=http.server.HTTPServer(("127.0.0.1", 8000), Engines).serve_forever, daemon=True).start()
    searxng = subprocess.Popen(["${pkgs.lib.getExe pkgs.searxng}"])
    while not started():
        assert searxng.poll() is None
        time.sleep(0.2)

    # an engine that refuses is passed over, and one that finds something is the last asked
    assert search(q="common")[0] == ["second"]
    assert asked == {"first": 1, "second": 1}
    # the same query again is answered from what was kept
    assert search(q="common")[0] == ["second"]
    assert asked == {"first": 1, "second": 1}
    # the refusal rests the engine, and an engine that finds nothing isn't the last asked
    assert search(q="obscure")[0] == ["last"]
    assert asked == {"first": 1, "second": 2, "last": 1}
    # nothing found and an engine refusing is told
    assert search(q="common", engines="first") == ([], ["first"])
    searxng.terminate()
  '';
in
pkgs.runCommand "searxng" { } ''
  export HOME=$TMPDIR SEARXNG_SETTINGS_PATH=${settings} PYTHONPATH=${../nixos}
  timeout 120 ${check}
  touch $out
''
