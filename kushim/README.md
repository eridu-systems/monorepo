# Kushim

Append-only event log in SQLite.

- An event has a kind, a header and a body, and is named by its hash, like a git commit.
- Branches: a mark points to the last event, and appending anywhere else forks.
- Events link to each other, and links are indexed both ways.
- Many processes can read and write one ledger at once.
- `follow` streams a branch, and resumes where it stopped.
- `Kushim.Remote` opens a ledger on another machine.

`Kushim` is the whole API, and starts with an example.

Named after Kushim, who signed for barley in Uruk some 5,000 years ago, and may be the first person whose name was written down.
