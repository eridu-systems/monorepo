# Binary cache and remote builds

Public keys are in the repository `private`: ssh host keys in `host-keys.nix`, cache signing keys in `signing-keys.nix`.

## Cache

`nixos/cache.nix`, which every host imports from `outputs.nix`. eridu, mattock and ur (`networking.wireguardMesh.caches`) run harmonia on port 5000 of their mesh address, and every machine has the others' in `substituters`. cache.nixos.org is asked first (priority 40; harmonia's is 50).

- Every machine, adze too, has a signing key of its own: `/data/nix-serve/secret-key` on eridu, `/persist/nix-signing/secret-key` elsewhere. The daemon signs what it builds with it, and harmonia what it serves, wherever the path was built.
- `nix-signing-key.service` makes the key if it is missing, and prints the machine's line for `signing-keys.nix` (`journalctl -u nix-signing-key`; the public half is also in `public-key`, beside the secret). The others trust the key once that line is deployed to them.
- `nix-sign-store.service` signs, once per key, what was in the store before the key.
- `fallback = true` is needed: nix remembers for a week that a cache exists, and without it a machine that has been switched off since fails the others' builds.
- A cache that is off costs a nix command up to 11 s (five tries of `connect-timeout`), so adze isn't one.

Check it from any machine of the mesh: `curl http://ADDRESS:5000/nix-cache-info`, or `nix path-info --store http://ADDRESS:5000 PATH`.

To rotate a machine's key, make the next one beside it as root: `nix-store --generate-binary-cache-key mattock.eridu.foo-3 new-secret new-public`. Put the public half at the end of the machine's list and switch every machine. Then move `new-secret` over `secret-key`, delete the `signed-with-*` files beside it, and restart `harmonia`, `nix-daemon` and `nix-sign-store`. Remove the old line when nothing signed with it matters.

## Remote builds

`nixos/builds.nix`, also on every host. The machines of `nixos/builders.nix` take builds from all the others, and every machine sends its own.

- Nix asks `nixos/build-hook.hs` about each derivation. The hook asks each machine that could build it, this one included, for the memory its builds may still use, its cores and the threads that run (`machine-report.socket`, port 5001 of the mesh address), takes the best and gives nix's own `nix __build-remote` that machine alone. A machine that doesn't answer in 2 s is passed over.
- eridu builds only what has `preferLocalBuild`, one at a time from each sender, and its nix-daemon with all its builds has 1 GB. Anything else waits until another machine can take it. ur takes none, as its memory is the agents'. Its own go to mattock too, and it builds them itself, two at a time within 4 GB, while mattock is off, but for those that require `big-parallel`, which wait.
- On mattock the builds and the agents' logins share one limit of memory (`nixos/build-budget.nix`), as nix-daemon runs in the slice of the user `agent`. Heavy work waits there until there is memory for it (2 GB, and 3 for a VM test) and the load allows it, a deploy's and then CI's before all other, else first come first served (`nixos/build-turn.hs`): the agents' `test` and `build` (`nixos/merkavah-v3/workers/src/Building.hs`), CI, and through the hook each derivation with a `requiredSystemFeatures` other than `ca-derivations`. CI says that it waits, and then for how long it did; for a derivation, only nix-daemon's journal on mattock does.
- mattock builds at most 12 derivations at once, whoever asks: a ghc takes up to 1.4 GB, and 12 of them just fit in its 18.7 GB. The next one says that it waits for a free build user ID. If builds wait long while cores are idle, raise `nix.nrBuildUsers` in `hosts/mattock`.
- The login is `nixbuild`, with the sender's ssh host key (`loginKeyFile` in `nixos/wireguard.nix`), from the sender's mesh address. It gives a nix daemon that doesn't trust it (`--force-untrusted`) and no shell. So every input that the builder can't substitute itself must be signed by a key in `signing-keys.nix`, and the sender can't change the builder's settings, such as its substituters or sandbox.
- What a machine receives it builds or refuses, and never sends on.

Check it as root: `nix store info --store 'ssh-ng://nixbuild@mattock?ssh-key=/etc/ssh/ssh_host_mldsa44_ed25519_key'`. "lacks a signature by a trusted key" means that the sender's public key isn't in the builder's configuration yet, or that the path is older than the key. `mesh-status` says whether the tunnels are up.
