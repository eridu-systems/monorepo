# Copies programs of the Nix store, and of what they refer to only what they load, into a directory that can be anywhere.
# bundle.py PLAN OUT: ./bundle.nix has the plan, and says what is where.
# Libraries are all in lib/, and found from where the one that needs them is. A program's interpreter can only be an absolute path: `interpreters` lists the programs, each with the offset of the zeros that whoever unpacks it writes the interpreter's path into.
import json
import os
import re
import shutil
import subprocess
import sys

STORE = re.compile(rb"/nix/store/(?:[0-9a-z]{32})?|(?<=/)[0-9a-z]{32}(?=-)")
# as long, and nowhere: what is left of the store's paths in a binary is read where nothing better was told, and must not find a store that happens to be there
NOWHERE = lambda path: (b"/not/there/" if path[0].startswith(b"/nix") else b"").ljust(len(path[0]), b"0")
ROOM = 4000

plan = json.load(open(sys.argv[1]))
out = sys.argv[2]
libraries = {}


def run(*command):
    return subprocess.run(command, check=True, capture_output=True, text=True).stdout


def is_elf(path):
    with open(path, "rb") as file:
        head = file.read(18)
    # neither objects nor archives
    return head[:4] == b"\x7fELF" and head[16] in (2, 3)


def copy(source, target):
    os.makedirs(os.path.dirname(target), exist_ok=True)
    shutil.copyfile(source, target)
    os.chmod(target, 0o755 if os.access(source, os.X_OK) else 0o644)


def library(name, path):
    path = os.path.realpath(path)
    if name in libraries:
        if name not in plan["libraries"] and libraries[name] != path and open(libraries[name], "rb").read() != open(path, "rb").read():
            print(f"two of {name}: {libraries[name]} is taken, and not {path}")
        return
    libraries[name] = path
    copy(path, f"{out}/lib/{name}")
    needs(path)


# What the file is linked with, and what it opens by a name.
def needs(path):
    directories = run("patchelf", "--print-rpath", path).strip().split(":")
    linked = run("patchelf", "--print-needed", path).split()
    with open(path, "rb") as file:
        opened = [name.decode() for name in re.findall(rb"(?<=\0)lib[\w.+-]+\.so(?:\.\d+)*(?=\0)", file.read())]
    for name in dict.fromkeys(linked + opened):
        directory = os.path.dirname(os.path.realpath(path))
        found = [f"{place}/{name}".replace("$ORIGIN", directory) for place in directories + [plan["libc"]]]
        found = [file for file in found if os.path.exists(file) and is_elf(file)]
        if name not in linked and name in plan["without"]:
            continue
        if found:
            library(name, found[0])
        elif name in linked:
            sys.exit(f"{path} needs {name}, which isn't in {directories}")


def fields(text):
    return {name: value.strip() for name, value in re.findall(r"^([\w-]+):((?:.*\n)(?:[ \t]+.*\n|\n(?=[ \t]))*)", text, re.M)}


# The packages of GHC's that the plan names, and those they depend on.
def packages():
    source, target = plan["packages"], f"{out}/ghc/lib/package.conf.d"
    os.makedirs(target)
    there = {}
    for file in sorted(os.listdir(source)):
        if file.endswith(".conf"):
            package = fields(open(f"{source}/{file}").read())
            there[package["id"]] = (file, package)
    root = os.path.dirname(os.path.realpath(source))
    wanted = [unit for unit, (_, package) in there.items() if package["name"] in plan["units"]]
    taken = {}
    while wanted:
        unit = wanted.pop()
        if unit not in taken:
            taken[unit] = there[unit]
            wanted += there[unit][1].get("depends", "").split()
    for unit, (file, package) in sorted(taken.items()):
        root = os.path.dirname(os.path.dirname(os.path.realpath(f"{source}/{file}")))
        directories = lambda field: package.get(field, "").replace("${pkgroot}", root).split()
        for directory in directories("import-dirs"):
            for place, _, names in os.walk(directory):
                for name in names:
                    if name.endswith(".dyn_hi"):
                        copy(f"{place}/{name}", f"{out}/ghc/lib/units/{unit}/{os.path.relpath(place, directory)}/{name}")
        for name in package.get("hs-libraries", "").split():
            for directory in directories("dynamic-library-dirs"):
                for there_ in os.listdir(directory) if os.path.isdir(directory) else []:
                    if re.fullmatch(rf"lib{re.escape(name)}(_thr)?-ghc[\d.]+\.so", there_):
                        library(there_, f"{directory}/{there_}")
        for name in package.get("extra-libraries", "").split():
            for directory in directories("dynamic-library-dirs"):
                file_ = f"{directory}/lib{name}.so"
                if os.path.exists(file_) and is_elf(file_):
                    soname = run("patchelf", "--print-soname", file_).strip()
                    library(soname, file_)
                    if not os.path.lexists(f"{out}/lib/lib{name}.so"):
                        os.symlink(soname, f"{out}/lib/lib{name}.so")
        constants = [f"{directory}/DerivedConstants.h" for directory in directories("include-dirs")]
        # neither C's headers nor documentation come along
        package = {field: value for field, value in package.items() if field not in ("include-dirs", "data-dir", "haddock-interfaces", "haddock-html")}
        package["import-dirs"] = f"${{pkgroot}}/units/{unit}"
        for field in ("library-dirs", "library-dirs-static", "dynamic-library-dirs"):
            package[field] = "${pkgroot}/../../lib"
        for header in filter(os.path.exists, constants):
            # GHC itself reads this one
            copy(header, f"{out}/ghc/lib/units/{unit}/DerivedConstants.h")
            package["include-dirs"] = f"${{pkgroot}}/units/{unit}"
        with open(f"{target}/{file}", "w") as conf:
            for field, value in package.items():
                conf.write(f"{field}:\n    {value}\n" if value else f"{field}:\n")


# Has it find its libraries, and gives the offset of its interpreter, if it has one.
def loosen(path):
    if path.split("/")[-1].startswith("ld-linux"):
        return None
    run("strip", "--strip-all", path)
    back = os.path.relpath(f"{out}/lib", os.path.dirname(path))
    run("patchelf", "--set-rpath", "$ORIGIN" if back == "." else f"$ORIGIN/{back}", path)
    # some libraries have an interpreter, which nothing reads
    if ".so" in os.path.basename(path):
        return None
    run("patchelf", "--set-interpreter", "x" * ROOM, path)
    data = open(path, "rb").read()
    assert data.count(b"x" * ROOM) == 1
    with open(path, "wb") as file:
        file.write(data.replace(b"x" * ROOM, bytes(ROOM)))
    return data.index(b"x" * ROOM)


# first, as these are taken where there are two of a name
for name, path in plan["libraries"].items():
    library(name, path)
for target, source in plan["files"].items():
    if os.path.isdir(source):
        for place, _, names in os.walk(source):
            for name in names:
                file, there = f"{place}/{name}", f"{out}/{target}/{os.path.relpath(place, source)}/{name}"
                if os.path.islink(file) and not os.readlink(file).startswith("/"):
                    os.makedirs(os.path.dirname(there), exist_ok=True)
                    os.symlink(os.readlink(file), there)
                else:
                    copy(file, there)
                    if is_elf(file):
                        needs(os.path.realpath(file))
    else:
        copy(source, f"{out}/{target}")
        if is_elf(source):
            needs(os.path.realpath(source))
packages()

interpreters = []
for place, _, names in os.walk(out):
    for name in names:
        path = f"{place}/{name}"
        if os.path.islink(path):
            continue
        if is_elf(path):
            offset = loosen(path)
            if offset is not None:
                interpreters.append(f"{offset} {os.path.relpath(path, out)}\n")
        data = open(path, "rb").read()
        if name.startswith("ld-linux"):
            # what isn't here is the system's, as its graphics drivers are
            data, count = re.subn(rb"/nix/store/[^/\0]*(/etc/ld\.so\.cache)\0", lambda path: path[1].ljust(len(path[0]), b"\0"), data)
            assert count == 1
        if b"\0" in data and STORE.search(data):
            with open(path, "wb") as file:
                file.write(STORE.sub(NOWHERE, data))
with open(f"{out}/interpreters", "w") as file:
    file.writelines(sorted(interpreters))
