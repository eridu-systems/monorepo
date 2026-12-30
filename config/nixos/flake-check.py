# flake-check FLAKE [slow]: what `nix flake check` does, in about a gigabyte: evaluates each output of the
# flake, and builds its checks, and the slow ones if asked. It takes AT_ONCE times that.
# `nix flake check` keeps all that it evaluated until its end, some GB for a few NixOS systems. Here a `nix eval`
# evaluates PIECE outputs in turn until it goes over the budget, and another starts from the output that it was at.
# (nix-eval-jobs does the same, but its workers never collect garbage.) An output that goes over it alone has failed.
# AT_ONCE of them run beside each other, and the checks build as soon as they are evaluated.
import json
import os
import re
import signal
import subprocess
import sys
import threading
import time
from concurrent.futures import ThreadPoolExecutor

NIX, BUDGET, LARGER, FLAKE, *SLOW = sys.argv[1:]
PIECE = 20
AT_ONCE = 3
MARK = "trace: flake-check "
TOPLEVEL = ".config.system.build.toplevel"
# a heap that grows by a tenth between collections, not a third
ENVIRONMENT = os.environ | {"GC_FREE_SPACE_DIVISOR": "10"}

PATHS = """
outputs: system:
let
  names = builtins.attrNames;
  each = kind: builtins.concatMap (system: map (name: [ kind system name ]) (names outputs.${kind}.${system})) (names (outputs.${kind} or { }));
in
{
  slow = names (outputs.slowChecks.${system} or { });
  paths =
    each "checks" ++ each "packages" ++ each "devShells"
    ++ map (system: [ "formatter" system ]) (names (outputs.formatter or { }))
    ++ map (name: [ "nixosConfigurations" name "config" "system" "build" "toplevel" ]) (names (outputs.nixosConfigurations or { }));
}
"""

EVALUATE = """
outputs: paths:
builtins.foldl' (
  _: path:
  let
    output = builtins.foldl' (value: name: value.${name}) outputs path;
  in
  builtins.trace "flake-check ${output.drvPath} ${output.outPath}" null
) null paths
"""


def nix(*arguments, **options):
    return subprocess.run([NIX, *arguments], stdout=subprocess.PIPE, text=True, check=True, **options).stdout


def of_outputs(function, *arguments):
    literals = " ".join(f"(builtins.fromJSON {json.dumps(json.dumps(argument))})" for argument in arguments)
    return ["eval", "--json", "--expr", f"({function}) (builtins.getFlake {json.dumps(url)}).outputs {literals}"]


def resident(process):
    try:
        with open(f"/proc/{process.pid}/statm") as file:
            return int(file.read().split()[1]) * os.sysconf("SC_PAGE_SIZE")
    except (FileNotFoundError, ProcessLookupError):
        return 0


def budget(path):
    """The MiB that an output may take, by its name: LARGER has those that may take more."""
    return json.loads(LARGER).get(path[-1], int(BUDGET))


def watch(process, evaluating, over):
    while process.poll() is None:
        if resident(process) > budget(evaluating()) * 2**20:
            over.set()
            process.send_signal(signal.SIGKILL)
        time.sleep(0.05)


def evaluate(paths):
    """The derivation and the store path of each output that evaluates, and the paths of the others."""
    evaluated, failed = [], []
    while paths:
        over = threading.Event()
        done = 0
        process = subprocess.Popen([NIX, *of_outputs(EVALUATE, paths)], stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, text=True, env=ENVIRONMENT)
        watcher = threading.Thread(target=watch, args=(process, lambda: paths[min(done, len(paths) - 1)], over))
        watcher.start()
        for line in process.stderr:
            if line.startswith(MARK):
                evaluated.append((paths[done], *line.removeprefix(MARK).split()))
                done += 1
            else:
                sys.stderr.write(line)
        watcher.join()
        paths = paths[done:]
        if paths and (done == 0 or not over.is_set()):
            if over.is_set():
                print(f"error: it takes more than the {budget(paths[0])} MiB that an output may", file=sys.stderr)
            say_failed("evaluate", paths[0])
            failed.append(paths[0])
            paths = paths[1:]
    return evaluated, failed


def say_failed(what, path):
    """In the words that ci-failed-checks looks for (ci/default.nix)."""
    print(f"error: failed to {what} attribute '{'.'.join(path).removesuffix(TOPLEVEL)}'", file=sys.stderr, flush=True)


def build(outputs):
    """Whether they all build. Of those that don't, `broken` has the derivations at fault."""
    if not outputs:
        return True
    installables = "".join(f"{derivation}^*\n" for _, derivation, _ in outputs)
    command = [NIX, "build", "--stdin", "--no-link", "--keep-going", "--print-build-logs"]
    process = subprocess.Popen(command, stdin=subprocess.PIPE, stderr=subprocess.PIPE, text=True, errors="replace")
    timer = threading.Timer(7200, process.kill)
    timer.start()
    process.stdin.write(installables)
    process.stdin.close()
    derivation = None
    for line in process.stderr:
        sys.stderr.write(line)
        if derivation and "dependenc" not in line:
            broken.append(derivation)
        cannot = re.search(r"Cannot build '(\S+)'", line)
        derivation = cannot and cannot[1]
    timer.cancel()
    if process.wait() == 0:
        return True
    if process.returncode == -signal.SIGKILL:
        print("error: the builds took more than 2 hours", file=sys.stderr)
    for path, _, output in outputs:
        if subprocess.run([NIX, "path-info", output], capture_output=True).returncode != 0:
            say_failed("build", path)
    return False


def why(log):
    """The lines of a build's log that say why it failed: what tasty and the VM tests' driver mark, each with what is indented below it, or else the last ones."""
    said, below = [], None
    for line in log:
        indent = len(line) - len(line.lstrip())
        if re.search(r": +(FAIL|TIMEOUT)( \([^)]*\))?$| !!! Test ", line):
            said.append(line)
            below = (indent, 12)
        elif below and below[1] and indent > below[0]:
            said.append(line)
            below = (below[0], below[1] - 1)
        else:
            below = None
    return [line[:300] for line in (said or log[-15:])[:40]]


def say_why():
    """At the very end, from the line that the merge runner and ci-status look for."""
    print("What failed, and why:", file=sys.stderr)
    for derivation in dict.fromkeys(broken):
        log = subprocess.run([NIX, "log", derivation], stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True, errors="replace").stdout
        print(f"{derivation[44:].removesuffix('.drv')}:", *why(log.splitlines()), sep="\n  ", file=sys.stderr)


broken = []
url = json.loads(nix("flake", "metadata", "--json", FLAKE))["url"]
system = nix("config", "show", "system").strip()
found = json.loads(nix(*of_outputs(PATHS, system)))
slow = [["slowChecks", system, name] for name in found["slow"] if SLOW]


def start(pool, paths):
    return [pool.submit(evaluate, paths[start : start + PIECE]) for start in range(0, len(paths), PIECE)]


def finish(evaluations):
    """The outputs that evaluate, and how many don't."""
    results = [evaluation.result() for evaluation in evaluations]
    return [output for evaluated, _ in results for output in evaluated], sum(len(failed) for _, failed in results)


with ThreadPoolExecutor(AT_ONCE) as pool:
    of_checks = [path for path in found["paths"] if path[:2] == ["checks", system]]
    checks = start(pool, of_checks)
    slow_checks = start(pool, slow)
    others = start(pool, [path for path in found["paths"] if path not in of_checks])
    fast, bad_fast = finish(checks)
    built = [build(fast)]
    late, bad_late = finish(slow_checks)
    rest, bad_rest = finish(others)
failed = bad_fast + bad_late + bad_rest
print(f"{len(fast + late + rest)} outputs evaluate, {failed} don't", file=sys.stderr, flush=True)
built.append(build(late))
if broken:
    say_why()
sys.exit(0 if all(built) and failed == 0 else 1)
