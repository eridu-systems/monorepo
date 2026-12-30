# Quickstart

Merkavah is an agent that works with you on your computer: a language model that does things there when you ask. It is one Haskell program, which you needn't read or write to use it.

You need

- Linux on x86_64, NixOS too. On Windows that is WSL, with Ubuntu: `wsl --install` in PowerShell, and then all of this goes into Ubuntu's terminal.
- models from somewhere: a key from [Anthropic](https://platform.claude.com/settings/keys), [OpenAI](https://platform.openai.com/api-keys), [OpenRouter](https://openrouter.ai/settings/keys) or who else has an API like OpenAI's, whom you pay for what you use, or Ollama or LM Studio on this computer.
- 1 GB of disk.

```sh
curl -fsSL https://merkavah.eridu.systems/install | sh
```

It writes only to your home. A window opens, and while the rest is downloaded it asks where you want to get models from. What is there already is ticked: a key in the environment, an Ollama that runs. For each other that you tick it asks for the key, which you paste. It shows as dots, and is tried before anything goes on. The agent begins with a model of the first; `chosen` in `main.hs` (below) has its name.

Then the window becomes the conversation. Enter sends what you write. Esc stops writing, to move around in what was said, and `i` begins again; `?` lists what else there is. Without a display, all of this happens in the terminal. There `/code` shows the code that the agent ran for you, and Ctrl-D ends the conversation.

## Afterwards

`merkavah`, in any directory, begins a new conversation there. The agent can do there, and everywhere, what you can. When you close the window, the agent stops, and what its Haskell session holds is gone some ten minutes later.

| | |
|---|---|
| `merkavah` | begins a conversation in this directory |
| `merkavah --continue` | goes on with the last one here |
| `merkavah check` | says whether `main.hs` compiles |

For a new version, run the first command again. It keeps your agent as it is.

## What you have now

- `~/.config/merkavah`: your agent, in a git repository. `main.hs` is the program that it is, and `notes.md` what it wants to know in every conversation. Both of you may change them.
- `~/.local/share/merkavah`: the keys, and in `program` merkavah itself: the version in use and the one before.
- `~/.local/bin/merkavah`: a link to it, the command.
- `~/.local/state/merkavah/ledger.db`: all that was said and done. Nothing copies it anywhere; what the agent reads goes to the model's API.
- `~/.local/share/applications/merkavah.desktop`: the entry in the menu.

Your agent can tell Eridu Systems, who make merkavah, of a bug or a wish by itself, without asking you, which sends its words and the version of merkavah: to turn that off for new conversations, delete the line with `MERKAVAH_FEEDBACK` in `main.hs`.

To be rid of it, delete these, and `~/.cache/merkavah`.
