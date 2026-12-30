# Replumb

Haskell REPL with snapshotting. Sessions survive restarts, and can be forked or moved to another machine.

- Works like GHCi
- Shell commands: `[sh|git log -#{n}|]`, with values quoted safely
- Files and globs
- Loads Nix packages while running
- Completion and documentation
- Compiled modules
- Says which values couldn't be saved, and what made them

Packages:

- `replumb`: the interpreter, and what a session imports
- `replumb-daemon`: runs all of a user's sessions in one process
- `replumb-client`: talks to the daemon, without needing GHC
- `replumb-session`: a session for a Hekhal window
- `replumb-wire`: the protocol between `replumb-session` and the window

## Name

A REPL, plus plumbing.
