# The forced command of the user `git` (git-ssh.nix): git's transport and the merge runner's commands.
import os
import re
import shlex
import sys

root = sys.argv[1]


def refuse(why):
    print(f"git: {why}", file=sys.stderr)
    sys.exit(1)


def checked(path):
    path = os.path.normpath(path)
    if not path.startswith(root + "/") or "passwords.git" in path.split("/"):
        refuse(f"{path} is not a repository here")
    return path


def is_commit(word):
    return re.fullmatch("[0-9a-f]{40}(~1)?", word)


def asked_by_merge_runner(arguments):
    """Each whole, as an option such as log's --output writes files."""
    match arguments:
        case ["rev-parse", "refs/heads/main"]:
            return True
        case ["merge-base", "--is-ancestor", old, new]:
            return is_commit(old) and is_commit(new)
        case ["update-ref", "refs/ci/live", commit]:
            return is_commit(commit)
        case ["log", "--format=%an", commits, "--", *_]:
            old, _, new = commits.partition("..")
            return is_commit(old) and is_commit(new)
    return False


words = shlex.split(os.environ.get("SSH_ORIGINAL_COMMAND", ""))
if len(words) == 2 and words[0] in ("git-upload-pack", "git-receive-pack"):
    command = ["git", words[0].removeprefix("git-"), checked(words[1])]
elif words[:2] == ["git", "-C"] and asked_by_merge_runner(words[3:]):
    command = ["git", "-C", checked(words[2])] + words[3:]
else:
    refuse("only git's own transport and the merge runner's commands run here")

os.environ.update(
    GIT_AUTHOR_NAME="merge-runner",
    GIT_AUTHOR_EMAIL="merge-runner@eridu.systems",
    GIT_COMMITTER_NAME="merge-runner",
    GIT_COMMITTER_EMAIL="merge-runner@eridu.systems",
)
os.execvp("git", command)
