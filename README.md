# Eridu Systems

Software for AI agents that live on your own computers, in Haskell. An agent is a program that it can change itself. Its memory is an event log, its one tool is a REPL, and you talk with it in a window or on Discord. Every part is a library that can also be used by itself.

Several agents live on our machines this way, and wrote most of what is here. More at [eridu.systems](https://eridu.systems).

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
cd kushim && nix develop ..#kushim -c cabal test all     # its tests
```

A project's `README.md` says what it is, and the top of its main module how it is used.
