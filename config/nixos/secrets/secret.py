"""secret: the operator's command for the secrets that agents have fakes of. It asks the proxy (proxy.py), which never gives a value back."""

import argparse
import getpass
import json
import socket
import sys

parser = argparse.ArgumentParser(prog="secret", description="Secrets that agents only have fakes of.")
commands = parser.add_subparsers(dest="command", required=True)
add = commands.add_parser("add", help="add or replace one; its value is asked for, or read from stdin")
add.add_argument("name", help="the environment variable that agents find it in")
add.add_argument("--site", action="append", required=True, help="an exact host name")
add.add_argument("--place", action="append", required=True, help="`header NAME`, `form /PATH FIELD` or `json /PATH FIELD`")
add.add_argument("--for", dest="user", action="append", required=True, help="the Unix user of an agent")
commands.add_parser("remove").add_argument("name")
commands.add_parser("list")
arguments = parser.parse_args()

match arguments.command:
    case "add":
        value = getpass.getpass("value: ") if sys.stdin.isatty() else sys.stdin.read().rstrip("\r\n")
        asked = {"add": {"name": arguments.name, "value": value, "sites": arguments.site, "places": arguments.place, "users": arguments.user}}
    case "remove":
        asked = {"remove": arguments.name}
    case "list":
        asked = {"list": None}

with socket.socket(socket.AF_UNIX) as connection:
    try:
        connection.connect("/run/secrets-proxy/operator.sock")
    except OSError as error:
        sys.exit(f"secret: the proxy can't be asked: {error.strerror}")
    connection.sendall(json.dumps(asked).encode() + b"\n")
    answer = json.loads(connection.makefile().readline())
if "refused" in answer:
    sys.exit(f"secret: {answer['refused']}")
for secret in answer["secrets"]:
    print(f"{secret['name']}: at {', '.join(secret['sites'])}, in {', '.join(secret['places'])}, for {', '.join(secret['users'])}")
