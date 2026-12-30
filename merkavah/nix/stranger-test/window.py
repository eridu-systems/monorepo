# Runs a command on a terminal of the desktop of hekhal/nix/test-desktop.nix, and does in the window that it opens what a person would. It reads the window as a screen reader does.
# usage: window.py PICTURES COMMAND [TEXT KEYS]... LAST: the keys of each are typed once the window says its text, of which there is a picture first. `<Return>` is a key, and `paste:TEXT` pastes.

import os
import pty
import re
import subprocess
import sys
import threading
import time

pictures, command, *script, last = sys.argv[1:]
os.makedirs(pictures, exist_ok=True)
os.environ["WAYLAND_DISPLAY"] = os.path.join(os.environ["XDG_RUNTIME_DIR"], os.environ["WAYLAND_DISPLAY"])
# a person's desktop has the drivers that the machine has, and their own systemd
for name in ["VK_DRIVER_FILES", "LIBGL_ALWAYS_SOFTWARE", "LIBGL_DRIVERS_PATH", "GBM_BACKENDS_PATH", "__EGL_VENDOR_LIBRARY_FILENAMES", "SDL_VIDEO_DRIVER"]:
    os.environ.pop(name, None)
os.environ["XDG_RUNTIME_DIR"] = f"/run/user/{os.getuid()}"
# a desktop has a keyboard all the time, and this one only while a wtype runs: a window that has just been given one misses its first keys
keyboard = subprocess.Popen(["wtype", "-s", "100000000"])
child, terminal = pty.fork()
if child == 0:
    os.environ["TERM"] = "xterm"
    os.execvp("bash", ["bash", "-c", command])
said = b""


def listen():
    global said
    try:
        while chunk := os.read(terminal, 65536):
            said += chunk
    except OSError:
        pass


threading.Thread(target=listen, daemon=True).start()


def shown():
    try:
        return subprocess.run(["hekhal-test-reader"], capture_output=True, text=True, timeout=20).stdout.replace("\\n", " ")
    except subprocess.TimeoutExpired:
        return ""


def picture(name):
    time.sleep(1)
    subprocess.run(["grim", f"{pictures}/{name}.png"], check=True)


def wait(text):
    end = time.time() + 300
    while text not in (now := shown()):
        if time.time() > end:
            picture("failed")
            log = os.path.expanduser("~/.cache/merkavah/window.log")
            sys.exit(f"{said.decode(errors='replace')}\n{open(log).read() if os.path.exists(log) else ''}\nThe window says:\n{now}\nThis never came: {text}")
        time.sleep(0.5)


def do(keys):
    for part in re.split(r"(<\w+>)", keys):
        if part.startswith("paste:"):
            subprocess.run(["wl-copy"], input=part[6:], text=True, check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            subprocess.run(["wtype", "-s", "300", "-M", "ctrl", "v", "-m", "ctrl"], check=True)
        elif part:
            # one key after the other: typed at once, a colon has come out as a semicolon, its shift too late
            subprocess.run(["wtype", "-s", "300"] + (["-k", part[1:-1]] if part.startswith("<") else ["-d", "10", part]), check=True)


for number, (text, keys) in enumerate(zip(script[::2], script[1::2]), 1):
    wait(text)
    picture(f"{number:02}")
    do(keys)
wait(last)
picture("last")
print(re.sub(r"\x1b(\[[0-9;?]*[a-zA-Z]|[=>E])", "", said.decode(errors="replace")))
print(shown())
keyboard.kill()
