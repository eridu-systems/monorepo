"""Checks the texts that agents read: a skill has 10000 characters at most, and every source file says what it is for in a comment atop it.
usage: texts-check.py TREE"""
import re
import sys
from pathlib import Path

# A skill that is over it is cut, by what the code or another text says already, and the number stays.
LIMIT = 10000


def documented(path):
    text = path.read_text()
    if path.suffix == ".hs":
        return re.search(r"^-- \|.*\w", re.split(r"^module ", text, maxsplit=1, flags=re.M)[0], re.M)
    said = re.sub(r"\A(#!.*\n|\s*\n)*", "", text)
    return re.match(r"#.*\w", said) or path.suffix == ".py" and re.match(r'"""\s*\w', said)


tree = Path(sys.argv[1])
wrong = [
    f"{path.relative_to(tree)} doesn't start with a doc comment"
    for path in sorted(tree.rglob("*"))
    if path.suffix in {".hs", ".nix", ".py", ".sh"} and "fixtures" not in str(path.relative_to(tree)) and path.is_file() and not documented(path)
]
for path in sorted(tree.glob("config/nixos/skills/*/SKILL.md")):
    size = len(path.read_text().split("\n---\n", 1)[1])
    if size > LIMIT:
        wrong.append(f"the skill {path.parent.name} has {size} characters, more than {LIMIT}")
sys.exit("\n".join(wrong) or None)
