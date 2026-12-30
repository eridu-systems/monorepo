# A Messages API, and a page of 12,000 characters, that have an agent run three statements, and end well if their results are right: agent-test.py PROGRAM. Between the first two they kill the agent and its session's process, and during the third the agent alone.

import json
import re
import subprocess
import sys
import time
from http.server import BaseHTTPRequestHandler, HTTPServer

CALLS = [
    "jars <- pure (41 :: Int)\npage <- fetch \"http://127.0.0.1:8399/page\"\nputStrLn \"counted\"",
    "[sh|echo $MERKAVAH_BRANCH|]\n(jars +) . length . take 1 <$> Memory.search \"go by=the\"\npage\nmore it\nboard == Channel.ledgerOf \"board\"",
    "import Control.Concurrent\nthreadDelay 6000000\nputStrLn (\"sle\" <> \"pt\")",
]
HEADER = "http://127.0.0.1:8399/page (200)\n\n"
RESULTS = [
    "counted\nbound jars, page",
    f"tester\n\n42\n{HEADER}{'a' * 10000}\n… 2000 characters more: `more it`\n{HEADER}{'b' * 2000}\nTrue",
]
agents = []
done = []


def start():
    agents.append(subprocess.Popen(sys.argv[1:]))


class Fake(BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(200)
        self.send_header("content-type", "text/plain")
        self.end_headers()
        self.wfile.write(("a" * 10000 + "b" * 2000).encode())

    def do_POST(self):
        body = self.rfile.read(int(self.headers["content-length"])).decode()
        results = [
            re.sub(r"^(date|at)=.*\n", "", block["content"])
            for message in json.loads(body)["messages"]
            for block in message["content"]
            if block["type"] == "tool_result"
        ]
        if len(results) == 1 and len(agents) == 1:
            agents[-1].kill()
            subprocess.run(["pkill", "-9", "-f", "replumb .*socket"], check=True)
            start()
            return
        if len(results) < len(CALLS):
            block = {"type": "tool_use", "id": f"call-{len(results)}", "name": "haskell"}
            delta = {"type": "input_json_delta", "partial_json": json.dumps({"code": CALLS[len(results)]})}
        else:
            description = json.loads(body)["tools"][0]["description"]
            assert "Answers a message" in description and "nonsense" in description, description
            assert results[: len(RESULTS)] == RESULTS, results
            assert "is lost" not in body, body
            if "slept" in body:
                done.append(True)
            block = {"type": "text", "text": ""}
            delta = {"type": "text_delta", "text": "Done."}
        events = [
            {"type": "message_start", "message": {"model": "claude", "usage": {"input_tokens": 1}}},
            {"type": "content_block_start", "index": 0, "content_block": block},
            {"type": "content_block_delta", "index": 0, "delta": delta},
            {"type": "content_block_stop", "index": 0},
            {"type": "message_delta", "delta": {"stop_reason": "end_turn"}, "usage": {"output_tokens": 1}},
        ]
        self.send_response(200)
        self.end_headers()
        for event in events:
            self.wfile.write(f"data: {json.dumps(event)}\n\n".encode())
        if len(results) == 2 and len(agents) == 2:
            self.wfile.flush()
            self.close_connection = True
            self.connection.shutdown(2)
            time.sleep(2)
            agents[-1].kill()
            start()


server = HTTPServer(("127.0.0.1", 8399), Fake)
start()
while not done:
    server.handle_request()
agents[-1].kill()
