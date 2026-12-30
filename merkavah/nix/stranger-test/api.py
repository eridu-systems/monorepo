# An API that speaks OpenAI's protocol, with a model that repeats what it was told, and runs what it is told to look at: "look: STATEMENT". When it is told something slowly, it takes three seconds.

import json
import time
from http.server import BaseHTTPRequestHandler, HTTPServer


def answer(messages):
    last = messages[-1]
    text = last["content"] if isinstance(last["content"], str) else "".join(part["text"] for part in last["content"])
    if last["role"] == "tool":
        return {"content": f"I saw this: {text}"}
    if "look: " in text:
        code = json.dumps({"code": text.split("look: ")[1]})
        return {"tool_calls": [{"index": 0, "id": f"call-{len(messages)}", "type": "function", "function": {"name": "haskell", "arguments": code}}]}
    return {"content": f"I heard this: {text}"}


class API(BaseHTTPRequestHandler):
    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers["content-length"])))
        if self.headers["authorization"] != "Bearer the-key":
            self.send_response(401)
            self.end_headers()
            self.wfile.write(b'{"error": {"message": "No such key."}}')
            return
        delta = answer(request["messages"])
        if "slowly" in delta.get("content", "").lower():
            time.sleep(3)
        self.send_response(200)
        self.end_headers()
        for choice in [{"delta": delta}, {"delta": {}, "finish_reason": "tool_calls" if "tool_calls" in delta else "stop"}]:
            self.wfile.write(f"data: {json.dumps({'choices': [{'index': 0, **choice}]})}\n\n".encode())
        self.wfile.write(b"data: [DONE]\n\n")


HTTPServer(("127.0.0.1", 8518), API).serve_forever()
