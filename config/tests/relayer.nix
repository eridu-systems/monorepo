# nixos/relayer.nix with two accounts of Claude Code, on a stand-in for it that answers with the token it is given: each account is used
# when its token is in place, and passed over when it isn't. A third account's ChatGPT login is renewed in place, by a stand-in for OpenAI.
{ pkgs, relayer }:
let
  claude = pkgs.writers.writePython3Bin "claude" { doCheck = false; } ''
    import json, os, sys

    def emit(**line):
        print(json.dumps(line), flush=True)

    def event(kind, **body):
        emit(type="stream_event", parent_tool_use_id=None, session_id="fake", event={"type": kind, **body})

    for line in sys.stdin:
        emit(type="system", subtype="init", session_id="fake", tools=[])
        event("message_start", message={"id": "msg_fake", "type": "message", "role": "assistant", "model": "claude-test", "content": [], "stop_reason": None, "stop_sequence": None, "usage": {"input_tokens": 1, "output_tokens": 1}})
        event("content_block_start", index=0, content_block={"type": "text", "text": ""})
        event("content_block_delta", index=0, delta={"type": "text_delta", "text": f"PONG {os.environ['CLAUDE_CODE_OAUTH_TOKEN']} {os.environ['CLAUDE_CONFIG_DIR']}"})
        event("content_block_stop", index=0)
        event("message_delta", delta={"stop_reason": "end_turn", "stop_sequence": None}, usage={"output_tokens": 1})
        event("message_stop")
        emit(type="result", subtype="success", is_error=False, result="", session_id="fake")
  '';
  openai = pkgs.writers.writePython3Bin "openai" { doCheck = false; } ''
    import base64, http.server, json

    class OpenAI(http.server.BaseHTTPRequestHandler):
        def do_POST(self):
            self.rfile.read(int(self.headers["content-length"]))
            renewing = self.path == "/oauth/token"
            self.send_response(200 if renewing else 500)
            self.end_headers()
            if renewing:
                self.wfile.write(json.dumps({"access_token": "new." + base64.urlsafe_b64encode(b'{"exp":4102444800}').decode().rstrip("=") + ".s", "refresh_token": "new-refresh"}).encode())

    http.server.HTTPServer(("127.0.0.1", 8300), OpenAI).serve_forever()
  '';
in
pkgs.testers.runNixOSTest {
  name = "relayer";
  nodes.machine =
    { lib, ... }:
    {
      imports = [ ../nixos/relayer.nix ];
      config = {
        _module.args = { inherit relayer; };
        services.relayer = {
          enable = true;
          inherit claude;
          agy = pkgs.writeShellScriptBin "agy" "exit 1";
          accounts = [
            {
              name = "barley";
              kind = "claude-code";
              modelPrefix = "claude-";
              stateDirectory = "/var/lib/relayer";
              oauthTokenFile = "/data/relayer/oauth-token";
            }
            {
              name = "goat";
              kind = "claude-code";
              modelPrefix = "claude-";
              oauthTokenFile = "/data/relayer/oauth-token-goat";
            }
            {
              name = "chatgpt";
              kind = "chatgpt";
              modelPrefix = "gpt-";
              loginFile = "/data/relayer/chatgpt/auth.json";
              baseUrl = "http://127.0.0.1:8300";
              issuer = "http://127.0.0.1:8300";
            }
          ];
        };
        systemd.services.openai = {
          wantedBy = [ "multi-user.target" ];
          serviceConfig.ExecStart = lib.getExe openai;
        };
      };
    };
  testScript = ''
    import base64, json

    def ask(model="claude-test"):
        body = json.dumps({"model": model, "max_tokens": 10, "messages": [{"role": "user", "content": "ping"}]})
        out = machine.succeed(f"curl -sS -w '\n%{{http_code}}' -H \"x-api-key: $(cat /data/relayer/api-key)\" -H 'content-type: application/json' --data '{body}' http://127.0.0.1:8200/v1/messages")
        answer, status = out.rsplit("\n", 1)
        return int(status), answer

    def answered_by(token, directory):
        status, answer = ask()
        assert status == 200 and json.loads(answer)["content"][0]["text"] == f"PONG {token} {directory}/claude", answer

    def install(name, token):
        machine.succeed(f"echo {token} | install -m 0640 -g relayer /dev/stdin /data/relayer/{name}")

    machine.wait_for_unit("relayer.service")
    machine.wait_for_open_port(8200)

    with subtest("with no token in place the service runs and refuses"):
        assert ask()[0] == 502

    with subtest("the account whose token is missing is passed over"):
        install("oauth-token", "token-1")
        answered_by("token-1", "/var/lib/relayer")
        machine.succeed("rm /data/relayer/oauth-token")
        install("oauth-token-goat", "token-2")
        answered_by("token-2", "/var/lib/relayer/accounts/goat")

    with subtest("a ChatGPT login is renewed in its file, which relayer alone reads"):
        expired = "old." + base64.urlsafe_b64encode(b'{"exp":0}').decode().rstrip("=") + ".s"
        login = json.dumps({"tokens": {"access_token": expired, "refresh_token": "old-refresh", "account_id": "account"}})
        machine.succeed(f"echo '{login}' | install -m 0600 -o relayer -g relayer /dev/stdin /data/relayer/chatgpt/auth.json")
        machine.wait_for_open_port(8300)
        ask("gpt-test")
        renewed = json.loads(machine.succeed("cat /data/relayer/chatgpt/auth.json"))["tokens"]
        assert (renewed["access_token"].split(".")[0], renewed["refresh_token"]) == ("new", "new-refresh"), renewed
        assert machine.succeed("stat -c '%a %U' /data/relayer/chatgpt/auth.json").strip() == "600 relayer"

    with subtest("the operator's smoke check reaches the service"):
        machine.succeed("relayer-smoke login >&2")

    machine.succeed("test $(systemctl show -P NRestarts relayer.service) = 0")
  '';
}
