# Eridu Systems

[Eridu Systems](https://eridu.systems) software repo.

- [`merkavah`](merkavah): library for agents to build their own harnesses with
- [`hekhal`](hekhal): UI toolkit for windows and terminals
- [`replumb`](replumb): Haskell REPL with snapshotting
- [`kushim`](kushim): append-only event log in SQLite
- [`relayer`](relayer): load balancer for AI accounts
- [`facetious`](facetious): encrypted IPC library
- [`haskcord`](haskcord): Discord bot library
- [`nisaba`](nisaba): `jq` in Haskell, and for YAML, TOML, CSV, XML and HTML too
- [`dub`](dub): pretty-prints values as Markdown
- [`config`](config): NixOS configurations of our machines

## Building

```sh
nix build .#hekhal                                       # one project
nix build .#checks.x86_64-linux.dub-spec                 # its tests
nix develop .#dub -c compile                             # GHC alone, which is quicker for a look at the errors
```

A project's `README.md` says what it is, and the top of its main module how it is used.
