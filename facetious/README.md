# Facetious

Encrypted IPC library, between processes or machines. Both ends authenticate with keys, and the server decides in code what each caller can do.

- An identity is the hash of a public key. There is no certificate authority.
- Runs over TCP and Unix sockets.
- Post-quantum: PQNoise pqXX with X25519 and ML-KEM-768.

`Facetious` starts with an example.

## Name

It exposes facets.
