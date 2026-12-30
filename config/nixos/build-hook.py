# nix's build-hook: nix asks it `try` for each derivation, and it answers `decline` (build it here), `postpone` (ask again
# later) or `accept`. It picks the machine and has `nix __build-remote`, given that machine alone, do the rest.
import json
import os
import pwd
import re
import socket
import struct
import subprocess
import sys
import threading
import time
from concurrent.futures import ThreadPoolExecutor

NIX, CONFIG, VERBOSITY = sys.argv[1:]
with open(CONFIG) as file:
    config = json.load(file)


def read(count):
    data = b""
    while len(data) < count:
        chunk = os.read(0, count - len(data))
        if not chunk:
            sys.exit(0)
        data += chunk
    return data


def read_int():
    return struct.unpack("<Q", read(8))[0]


def read_string():
    length = read_int()
    return read((length + 7) // 8 * 8)[:length]


def integer(value):
    return struct.pack("<Q", value)


def string(value):
    return integer(len(value)) + value + bytes(-len(value) % 8)


def write_line(line):
    os.write(2, line + b"\n")


ENOUGH = 3 * 2**20  # KiB


def score(machine, report):
    """The speed that the load leaves, and less of it where there isn't the memory that most builds do with."""
    available, cores, load = map(float, report.split())
    return min(available, ENOUGH) * machine["speedFactor"] / (1 + load / cores)


def report(machine):
    try:
        with socket.create_connection((machine["address"], config["reportPort"]), timeout=2) as connection:
            return connection.makefile().readline()
    except OSError:
        return ""


def ranked(machines):
    """The machines that answer, the best first."""
    with ThreadPoolExecutor(len(machines)) as pool:
        reports = list(pool.map(report, machines))
    scores = [(score(machine, said), machine) for machine, said in zip(machines, reports) if said]
    return [machine for _, machine in sorted(scores, key=lambda scored: -scored[0])]


def prefers_local_build(derivation):
    with open(derivation, "rb") as file:
        return re.search(rb'\("preferLocalBuild","1"\)|\\"preferLocalBuild\\":true', file.read()) is not None


def builder(machine):
    features = ",".join(machine["supportedFeatures"]) or "-"
    return (
        f"ssh-ng://{machine['sshUser']}@{machine['hostName']} {machine['system']} {machine['sshKey']}"
        f" {machine['maxJobs']} {machine['speedFactor']} {features}"
    ).encode()


def send(machine, settings, request):
    """Has the machine build it, and doesn't return, or returns because it has no slot or can't be reached."""
    remote = subprocess.Popen(
        [NIX, "__build-remote", VERBOSITY], stdin=subprocess.PIPE, stderr=subprocess.PIPE, pass_fds=[4, 5]
    )
    settings = settings | {b"builders": builder(machine), b"max-jobs": b"0"}
    remote.stdin.write(b"".join(integer(1) + string(name) + string(value) for name, value in settings.items()))
    remote.stdin.write(integer(0) + request)
    remote.stdin.flush()
    for line in remote.stderr:
        if line == b"# accept\n":
            os.write(2, line)
            # it has this process's standard error, whose end tells nix that the build is done
            if turn:
                turn.give_up()
            threading.Thread(target=forward_input, args=[remote.stdin], daemon=True).start()
            for rest in remote.stderr:
                os.write(2, rest)
            sys.exit(remote.wait())
        if line.startswith(b"# "):
            break
        os.write(2, line)
    remote.stdin.close()
    remote.wait()


def forward_input(remote):
    while chunk := os.read(0, 65536):
        remote.write(chunk)
        remote.flush()
    remote.close()


def rank_of_client():
    """The place in `first` of the user whose builds these are, or 9: nix-daemon runs each client's in a process of its own, the parent of this one, whose argument is the client's pid."""
    try:
        with open(f"/proc/{os.getppid()}/cmdline", "rb") as file:
            client = int(file.read().split(b"\0")[1])
        return config["first"].index(pwd.getpwuid(os.stat(f"/proc/{client}").st_uid).pw_name)
    except (OSError, ValueError, IndexError, KeyError):
        return LAST


class Turn:
    """A place in the queue of the heavy builds (build-turn.py), for any that takes no more than `size` MiB."""

    def __init__(self, size):
        self.size = size
        self.process = subprocess.Popen([*config["turn"], str(size), str(RANK)])

    def wait_briefly(self):
        """Long enough for one that needn't wait, as nix asks again only after 5 s."""
        try:
            self.process.wait(0.3)
        except subprocess.TimeoutExpired:
            pass

    def has_come(self):
        return self.process.poll() is not None

    def give_up(self):
        self.process.terminate()
        self.process.wait()


LAST = 9
RANK = rank_of_client()
# the load for each thread with which light builds wait too
BUSY = 1.5
turn = None
reported = (0, "")


def is_busy():
    """Whether this machine has threads or memory for no more light builds, by what it reported in the last 2 s."""
    global reported
    if time.monotonic() - reported[0] > 2:
        reported = (time.monotonic(), report(config["here"]))
    if not reported[1]:
        return False
    available, cores, load = map(float, reported[1].split())
    return load > BUSY * cores or available < config["heavyBuild"] * 1024


def build_here(features, slot):
    """The answer for a build that is this machine's to do: a heavy one, which is one that needs a feature, waits for its turn, and a light one while the machine is busy. Nix asks about one derivation at a time, and all others wait meanwhile, so nothing waits for long here."""
    global turn
    if not (slot and config["turn"]):
        return b"decline"
    if not features:
        # those who go first have the threads
        return b"postpone" if RANK == LAST and is_busy() else b"decline"
    size = max(config["sizes"].get(feature.decode(), config["heavyBuild"]) for feature in features)
    if turn and turn.size < size:
        turn.give_up()
        turn = None
    if not turn:
        turn = Turn(size)
        turn.wait_briefly()
    if not turn.has_come():
        return b"postpone"
    turn = None
    return b"decline"


def answer(settings):
    if read_string() != b"try":
        sys.exit(0)
    slot_here, system, derivation = read_int(), read_string(), read_string()
    features = [read_string() for _ in range(read_int())]
    request = b"".join(
        [string(b"try"), integer(0), string(system), string(derivation), integer(len(features)), *map(string, features)]
    )
    here = config["here"]
    prefers_local = prefers_local_build(derivation)
    allowed_here = prefers_local or not here["preferLocalBuildOnly"]
    refusal = f"{here['hostName']} builds only what has preferLocalBuild, not {derivation.decode()}".encode()

    # a machine that sent the build here, or --builders ''
    if not settings[b"builders"]:
        return build_here(features, slot_here) if allowed_here else refusal

    def able(machine):
        return (
            system.decode() == machine["system"]
            and {feature.decode() for feature in features} <= set(machine["supportedFeatures"])
            and (prefers_local or not machine["preferLocalBuildOnly"])
        )

    others = [machine for machine in config["machines"] if able(machine)]
    if not others:
        return build_here(features, slot_here) if allowed_here else refusal
    for machine in ranked(others + [here] * (slot_here and allowed_here and able(here))):
        if machine is here:
            return build_here(features, slot_here)
        send(machine, settings, request)
    return build_here(features, slot_here) if slot_here and allowed_here else b"postpone"


settings = {}
while read_int():
    name = read_string()
    settings[name] = read_string()
while True:
    write_line(b"# " + answer(settings))
