# A Messages API for an agent that changes its own program: become-test.py PROGRAM. It keeps the agent running as systemd would, and ends well once the agent has been a second program, a third that dies, and the second again, with what its session had bound.

import json
import subprocess
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler, HTTPServer


def change(before, after):
    return f"[sh|sed 's/{before}/{after}/' main.hs > new && mv new main.hs|]\nbecome"


CALLS = {
    "Go.": "flock <- pure (104100 :: Int)\n" + change("count sheep", "count geese\" oops"),
    "oops": change("geese. oops", "goats"),
    "became": "flock + 1",
    "104101": change("^    merkavah .*", "    fail \"the wolf\""),
    "went-back": "flock + 2",
}
seen = []
done = threading.Event()


class Fake(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["content-length"])))
        text = json.dumps(body["messages"][-1:], ensure_ascii=False)
        print("asked:", text[-1500:], flush=True)
        code = None
        # what it became has the whole lines of main.hs that changed, so that is looked for first
        if "went-back" in text:
            seen.append("went back")
            code = CALLS["went-back"]
        elif "became" in text:
            seen.append("became")
            assert "count goats" in text, text
            code = CALLS["became"]
        elif "oops" in text:
            assert "main.hs:" in text and "error" in text, text
            code = CALLS["oops"]
        elif "104101" in text:
            code = CALLS["104101"]
        elif "104102" in text:
            assert seen == ["became", "went back"], seen
            assert "count goats" in json.dumps(body), body
            done.set()
        elif "Go." in text:
            code = CALLS["Go."]
        if code:
            block = {"type": "tool_use", "id": f"call-{len(body['messages'])}", "name": "haskell"}
            delta = {"type": "input_json_delta", "partial_json": json.dumps({"code": code})}
        else:
            block = {"type": "text", "text": ""}
            delta = {"type": "text_delta", "text": "Done."}
        self.send_response(200)
        self.end_headers()
        for event in [
            {"type": "message_start", "message": {"model": "claude", "usage": {"input_tokens": 1}}},
            {"type": "content_block_start", "index": 0, "content_block": block},
            {"type": "content_block_delta", "index": 0, "delta": delta},
            {"type": "content_block_stop", "index": 0},
            {"type": "message_delta", "delta": {"stop_reason": "end_turn"}, "usage": {"output_tokens": 1}},
        ]:
            self.wfile.write(f"data: {json.dumps(event)}\n\n".encode())


def keep_running():
    while not done.is_set():
        agent = subprocess.Popen(sys.argv[1:])
        while agent.poll() is None and not done.is_set():
            time.sleep(0.2)
        if done.is_set():
            agent.kill()
        else:
            print("the agent ended with", agent.returncode, flush=True)


threading.Thread(target=HTTPServer(("127.0.0.1", 8399), Fake).serve_forever, daemon=True).start()
keep_running()
