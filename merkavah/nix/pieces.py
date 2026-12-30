# Divides a directory of ./bundle.nix, so that what is needed first can come first.
# pieces.py PIECES PLAN BUNDLE OUT: PLAN is the bundle's, and PIECES has the pieces in their order, each with its name and the files and directories that it is for. What these load goes along, if no piece before has it, and `rest` is what is left. OUT/NAME.files lists each, and OUT/pieces/NAME.interpreters its programs.
import json
import os
import re
import subprocess
import sys

pieces, bundle, out = json.load(open(sys.argv[1])), sys.argv[3], sys.argv[4]
without = json.load(open(sys.argv[2]))["without"]
os.makedirs(f"{out}/pieces")
interpreters = dict(line.rstrip("\n").split(" ", 1)[::-1] for line in open(f"{bundle}/interpreters"))
taken = {"interpreters"}


def under(path):
    path = os.path.normpath(path)
    if os.path.isdir(f"{bundle}/{path}") and not os.path.islink(f"{bundle}/{path}"):
        return [file for name in sorted(os.listdir(f"{bundle}/{path}")) for file in under(f"{path}/{name}")]
    return [path]


def loaded(path):
    data = open(f"{bundle}/{path}", "rb").read()
    if data[:4] != b"\x7fELF" or data[16] not in (2, 3):
        return []
    linked = subprocess.run(["patchelf", "--print-needed", f"{bundle}/{path}"], check=True, capture_output=True, text=True).stdout.split()
    opened = [name.decode() for name in re.findall(rb"(?<=\0)lib[\w.+-]+\.so(?:\.\d+)*(?=\0)", data)]
    names = linked + [name for name in opened if name not in without]
    return [f"lib/{name}" for name in names if os.path.exists(f"{bundle}/lib/{name}")]


for piece, roots in [*((piece["name"], piece["files"]) for piece in pieces), ("rest", ["."])]:
    files = []
    wanted = [file for root in roots for file in under(root)]
    while wanted:
        file = wanted.pop()
        if file not in taken:
            taken.add(file)
            files.append(file)
            wanted += [] if os.path.islink(f"{bundle}/{file}") else loaded(file)
    with open(f"{out}/{piece}.files", "w") as list_:
        list_.writelines(f"{file}\n" for file in sorted(files))
    with open(f"{out}/pieces/{piece}.interpreters", "w") as list_:
        list_.writelines(f"{interpreters[file]} {file}\n" for file in sorted(files) if file in interpreters)
