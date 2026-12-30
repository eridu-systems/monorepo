# A session

Two public servers and one that pushes. The answers are as the servers give them, cut at "…".

In `main.hs`:

```haskell
haskell <- Replumb.tool "import Merkavah.Here\nimport Merkavah.MCP.Session\nuseServer \"deepWiki\" -- questions about GitHub repositories\nuseServer \"huggingFace\" -- models and datasets\nuseServer \"heartbeat\" -- reminders" […]
…
    <> Mcp.server "deepWiki" (Address "https://mcp.deepwiki.com/mcp" Anyone)
    <> Mcp.server "huggingFace" (Address "https://huggingface.co/mcp" Anyone)
    <> Mcp.server "heartbeat" (Command "heartbeat-mcpl" ["--stdio"])
    <> wakeWhen "pushed" (Mcp.from "heartbeat")
```

When a server is there for the first time, or its functions are others, an event says so:

```
tools from=huggingFace
- Run this to have huggingFace's tools as they are now:
  useServer "huggingFace"
  + hfWhoami
  + hubRepoDetails: repo_ids, config?, limit?, offset?, operations?, repo_type?, split?
  + hfFs: operations
```

`docOf "HuggingFace"` lists the functions, and `docOf "HuggingFace.hubRepoDetails"` has the arguments of one, with their types and what the server says of them. Each takes one object:

```haskell
> DeepWiki.askWikiQuestion [#repoName ["haskell/aeson"], #question "In one sentence: which module parses numbers?"]
`Data.Aeson.Parser.Internal` parses JSON numbers via its `scientific` parser.
…

> HuggingFace.hubRepoDetails [#repo_ids ["Qwen/Qwen3-8B"], #repo_type "model"]
# Qwen/Qwen3-8B
…
- **Parameters:** 8190.7M
```

What doesn't fit the schema isn't sent:

```haskell
> HuggingFace.hubRepoDetails [#repo_ids ["Qwen/Qwen3-8B"], #repo_tpye "modle"]
Nothing was sent to huggingFace:
There is no #repo_tpye. The nearest is "repo_type". There is #config, #limit, #offset, #operations, #repo_ids, #repo_type, #split.

> HuggingFace.hfFs [#operations [[#cmd "lst", #args ["x"]]]]
Nothing was sent to huggingFace:
#operations[0].cmd can't be "lst". The nearest is "ls". It is one of "ls", "cat", "attach", "stat", "find", "search".
```

What the server refuses throws in its words:

```haskell
> DeepWiki.readWikiStructure [#repoName "eridu/no-such"]
deepWiki: Error fetching wiki for eridu/no-such: Repository not found. Visit https://deepwiki.com/eridu/no-such to index it.
```

An MCPL server pushes by itself, three seconds after `Heartbeat.reminderAdd [#message "Look at the barley.", #inSeconds 3]`:

```
pushed from=heartbeat
- [reminder rem_example, set 2027-01-01T12:00:00+00:00 [Etc/UTC] · current time: …] Look at the barley.
```
