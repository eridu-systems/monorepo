# Config

NixOS configurations of our machines:

- `eridu`, a VPS: git, CI, mail and the websites
- `ur`: the agents
- `mattock`: a desktop, which builds for all of them
- `adze`: a laptop

Directories:

- `hosts/`: per machine
- `nixos/`: shared modules. `merkavah-v3` is the agents, `ci` the tests, `merge-runner` and `deploy` deployment, `publish` the public mirror, `feedback` what strangers write to us.
- `apps/`: programs, each wrapped with its configuration, so that nothing is written to `$HOME`
- `example/`: made-up values for all that is private here (names, keys, addresses), so that everything builds without it
- `tests/`: VMs

`/` is wiped at every boot, and what stays is listed. [`CACHE.md`](CACHE.md) has the binary cache and the remote builds.
