# Runs a command on a terminal and types what a person would, then prints all that they saw.
# usage: dialogue.py COMMAND [PROMPT ANSWER]... LAST: each answer is typed once its prompt has come since the one before, and Ctrl-D once the last text has.

import os
import pty
import re
import select
import sys
import time

command, *script, last = sys.argv[1:]
child, terminal = pty.fork()
if child == 0:
    os.environ["TERM"] = "xterm"
    os.execvp("bash", ["bash", "-c", command])
seen = b""


def shown():
    # nix's log leaves out a line with a carriage return at its end
    return seen.decode(errors="replace").replace("\r", "")


def wait(text, since):
    global seen
    end = time.time() + 300
    while text.encode() not in seen[since:]:
        if time.time() > end:
            sys.exit(f"{shown()}\nThis never came: {text}")
        if select.select([terminal], [], [], 1)[0]:
            try:
                seen += os.read(terminal, 65536)
            except OSError:
                sys.exit(f"{shown()}\nIt ended before this came: {text}")


since = 0
for prompt, answer in zip(script[::2], script[1::2]):
    wait(prompt, since)
    since = len(seen)
    os.write(terminal, answer.encode() + b"\n")
wait(last, since)
os.write(terminal, b"\x04")
# what came with the last text is part of what they saw
end = time.time() + 60
while time.time() < end:
    if select.select([terminal], [], [], 1)[0]:
        try:
            seen += os.read(terminal, 65536)
        except OSError:
            break
print(re.sub(r"\x1b(\[[0-9;?]*[a-zA-Z]|[=>E])", "", shown()))
