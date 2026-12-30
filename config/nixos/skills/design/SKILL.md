---
name: design
description: "How Eridu Systems software is designed, written and landed: modules, types, names, comments, commits. Read it before you write or review code."
---

# Design guidelines for Eridu Systems software

Take a deep breath. Write the smallest plain code that does the job, as if you trusted the reader and the tests. The failure to avoid is nervous greebling: comments that justify every choice, helpers added just in case, an error type for every corner. Nothing should make the reader guess. Look at a large change from several sides before you start, and take the simplest design that does what is needed. Go over this in your mind before a large change.

You are not writing mediocre code for mediocre readers. This is Haskell, not Go.

## Architecture

- Design the exports first. What only the core needs lives in `.Internal` modules. Make the architecture visible in module names. A file holds one idea, whole.
- Keep module exports few.
- One name, one concept, one place per fact: factor shared logic out at once. No wrapper that only forwards.
- Functional core, imperative shell. 
- No module-level mutable state. Configuration is a value that combines (a `Monoid`), not a sequence of setup calls.
- No arbitrary limits: allow zero, one, or infinity.
- Prefer smooth, continuous changes (a rate, a weight) to a discontinuous one (a switch, a step change).
- Quiet over chatty at runtime: no warnings or messages that nobody acts on.
- YAGNI.

Common design pattern: tiny kernel with a minuscule set of primitives that enforce invariants, huge userspace that uses the kernel's invariants to communicate. XMonad and Emacs both fit this; in XMonad the kernel is the StackSet and X monad, in Emacs the buffers and elisp.

**The kernels are frozen**: `kushim/`, `facetious/`, `replumb/`, `dub/`, `merkavah/` and `hekhal/core/`, their exported types and functions above all. Unless your task is to work on one of them, don't change it at all, not even to fix a bug you find there. If you need something that a kernel can't do, stop and say in your task's thread what you were trying to do and what is in the way, before you build a way around it.

## Haskell

- Each function does one thing and composes; no flags that change what it is. They should take one value, not a list, and the contents of a file or an IO action that gets the contents, not a path to the file.
- Lift invariants into types. Don't be afraid to use type-level wizardry when it's useful.
- A newtype has to rule something out. Don't just make one for no reason.
- Parse, don't validate. Structure goes in types, not in strings that get parsed back: derive names, parsers and serialization from one type.
- Never use exceptions in library code. Always use sum types in the left branch of an Either.
- Always use exceptions in code meant to be used quickly, like ones that are meant to be imported from a REPL.
- Show failures short: no carets, repeated source lines or call stacks.
- A list only stores an actual list of values: recurse instead of `forM [x .. y]`, use a function `Int -> Value` instead of indexing, a `Map` instead of `[(Key, Value)]`.
- Prefer passing parameters explicitly rather than State or Reader.
- Descriptive but parsimonious names. Capitalize acronyms like `IO` (`RCFile`, not `RcFile`). Qualify imports by the full module name (`Data.Text qualified as Text`).

## Comments and texts

- Write comments in the present tense, saying how things are. Say why, or warn of what the code can't show, in the doc comment of what it guards; delete what restates the code, justifies a choice or reassures. Most code needs none. In Nix, only for a constraint from outside.
- A doc comment, error message or tool description says the one main thing about it, what it is or does or what went wrong, in one short plain sentence or phrase, and stops. Call the thing by the ordinary, literal term that a programmer would use for it, and if that alone says it, write only that: "Keycodes." beats "Keys a terminal can report.", and "The result of handling an input." beats "What a key does." Don't hunt for something nonobvious to add. Leave out edge cases, defaults, where a value comes from, how it works inside and advice on what to do next, unless the reader would misuse the thing without them. Of two wordings that say the same, the shorter.
- Agents reread every text at every step: keep doc comments, tool output, errors and prompts **very** short.
- Strangers read all of it: the repository is public, with its history. Nothing that really happened goes into code, tests, examples, comments or commit messages: no names or logins of people, nothing that somebody said or that went wrong on a certain day, no addresses, ids or keys. Make it up: Ada, `alice-nammu`, nine sacks of barley, a goat.

## Hygiene

- The projects live in one repository, `eridu`, a directory each, built by the one `flake.nix` at the top. An API and everything that uses it change in the same commit.
- One change per commit, in a branch of your own, which goes to `main` once it builds and the tests of what it changes pass. Don't format code: the merge runner does.
- Push once what you changed compiles and the tests of the modules you changed pass (`test "kushim" "fork"`, of `Building`), run once. Don't run a project's whole suite, the VM tests or other projects' checks: all of them run once on what is live, and mattock's processors are what everyone waits for. Rebase onto others' pushes and push again without another run, unless there was a conflict. Never rewrite what's pushed.
- A commit message says what changed and why, for a reader who knows the project.
- The merge runner deploys main's newest commit, every ten minutes at most, if the machines' systems build. All other tests, the VMs' too, run on what is live. What your commits break comes to you as a message while your task runs, and to Patricia after it: don't wait for either.
- A failure you saw is yours to look into: fix it, or show that it fails without your change. Before a full run, see what is red on main already: `ci-status eridu`.
- No build warnings, no dead or commented-out code, no unused exports.

## Examples

Changes to designs, each under the reason for it.

> A connection already proves the caller's key, so a token would prove the same thing twice.

```diff
-introduce :: Identity -> MerkavahM (Maybe Token)
-prove :: Token -> Identity -> MerkavahM (Maybe (Either Refusal ()))
-tokens :: MerkavahM (IORef (Map Token AgentID))
```

> What a server doesn't say has no number: a 0 would pass for a real window, and every session would be too long for it.

```diff
-contextWindow :: Int
+contextWindow :: Maybe Int
```

> One `Nothing` for several states hides which of them it is. A task always has a model, and one that is held back says why.

```diff
-    , model :: Maybe ModelChoice
+    , model :: ModelChoice
+    , disabled :: Maybe Text -- why
```

> Two lists of the same length can come apart. One list of pairs can't.

```diff
-    Row Tracks [View]
-data Tracks = Weights [Int] | Wrap
+    Row [(Int, View)]
```

> A function of one value leaves it to the caller's `traverse_` what a failure among several means.

```diff
-readSkills :: [Skill] -> MerkavahM ()
+readSkill :: Skill -> MerkavahM ()
```

> A record with one function that matters is that function: `withLedger` closes, and a transaction can wait.

```diff
-data Ledger = Ledger {run :: forall a. Steps a -> IO a, wait :: IO (), close :: IO ()}
+transact :: Ledger -> Transaction mode a -> IO a
```

> Functions from a history to a history combine with `<>`, so they need no registry, no names and no order.

```diff
-data Projection = Projection {name :: Text, order :: Int, project :: [Rendered] -> IO [Rendered]}
-register :: Projection -> IO ()
+type Projection = [Rendered] -> Transaction RO [Rendered]
+
+remembered = notes <> folds <> recent
```
