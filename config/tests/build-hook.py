# nixos/build-hook.py as nix runs it, given stand-ins for nix, the machines' reports and build-turn: `build-hook.py HOOK`.
import json
import os
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time

HOOK = sys.argv[1]
directory = tempfile.mkdtemp()


def file(name, text, mode=0o644):
    path = os.path.join(directory, name)
    with open(path, "w") as opened:
        opened.write(text)
    os.chmod(path, mode)
    return path


def answer_reports(listener):
    while True:
        connection, _ = listener.accept()
        connection.sendall(b"8000000 8 0\n")
        connection.close()


reports = socket.create_server(("127.0.0.1", 0))
threading.Thread(target=answer_reports, args=[reports], daemon=True).start()

# takes every build and is done with it after a second
nix = file("nix", "#!/bin/sh\necho '# accept' >&2\nsleep 1\n", 0o755)
turns = os.path.join(directory, "turns")
# says what it was asked for, and waits for the file `come`, as build-turn does with a program that it runs
turn = file("turn", f"#!/bin/sh\necho \"$@\" >> {turns}\nwhile [ ! -e {directory}/come ]; do sleep 0.1; done\n", 0o755)
derivation = file("light.drv", "")


def machine(name, features):
    return {
        "hostName": name, "address": "127.0.0.1", "system": "x86_64-linux", "sshUser": "nixbuild", "sshKey": "/key",
        "maxJobs": 1, "speedFactor": 1, "supportedFeatures": features, "preferLocalBuildOnly": False,
    }  # fmt: skip


config = {
    "reportPort": reports.getsockname()[1],
    "turn": [turn],
    "first": [],
    "heavyBuild": 2,
    "sizes": {"nixos-test": 3},
    "machines": [machine("other", [])],
    "here": machine("here", ["big-parallel", "nixos-test"]) | {"speedFactor": 0.1},
}


def integer(value):
    return struct.pack("<Q", value)


def string(value):
    return integer(len(value)) + value.encode() + bytes(-len(value) % 8)


class Hook:
    def __init__(self):
        self.process = subprocess.Popen(
            [sys.executable, HOOK, nix, file("config", json.dumps(config)), "0"], stdin=subprocess.PIPE, stderr=subprocess.PIPE
        )
        self.process.stdin.write(integer(1) + string("builders") + string("@/machines") + integer(0))

    def ask(self, *features):
        """The answer about a derivation that needs the features."""
        request = [string("try"), integer(1), string("x86_64-linux"), string(derivation), integer(len(features)), *map(string, features)]
        self.process.stdin.write(b"".join(request))
        self.process.stdin.flush()
        return self.process.stderr.readline().decode().removeprefix("# ").strip()


def equal(found, expected):
    assert found == expected, (found, expected)


hook = Hook()
start = time.monotonic()
for _ in range(20):
    equal(hook.ask("big-parallel"), "postpone")
assert time.monotonic() - start < 1.5, "heavy builds that wait hold up the others"
equal(hook.ask("nixos-test"), "postpone")
equal(hook.ask("big-parallel"), "postpone")
with open(turns) as asked:
    equal(asked.read().split(), ["2", "9", "3", "9"])
file("come", "")
time.sleep(0.5)
equal(hook.ask("big-parallel"), "decline")
os.unlink(os.path.join(directory, "come"))

equal(hook.ask("big-parallel"), "postpone")
start = time.monotonic()
equal(hook.ask(), "accept")
hook.process.stdin.close()
hook.process.stderr.read()
assert time.monotonic() - start < 5, "a build that was sent away isn't done until the turn of a waiting one comes"
