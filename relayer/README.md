# Relayer

Load balancer for AI accounts. Add any Claude, Gemini and ChatGPT subscriptions, API keys and local models, and use them all at one address, through Anthropic's Messages API or either of OpenAI's (Responses and Chat Completions).

- Claude runs through Claude Code and Gemini through Antigravity, both patched ([`nix/`](nix)) so that the model sees only what you sent. ChatGPT and the APIs are called directly.
- Any program works with any account: a request is translated when the account speaks another API, and goes on as it came when it speaks the same one.
- Sessions stay open between requests, so prompt caching works.
- Requests go to the account with the cached conversation, or the most usage left, among those that have the model you asked for.

## Accounts

```json
[
  {"name": "claude", "kind": "claude-code", "modelPrefix": "claude-", "oauthTokenFile": "/data/claude"},
  {"name": "openai", "kind": "openai", "keyFile": "/data/openai"},
  {"name": "openrouter", "kind": "openai", "baseUrl": "https://openrouter.ai/api/v1", "keyFile": "/data/openrouter", "creditUsd": 20},
  {"name": "llama", "kind": "chat-completions", "baseUrl": "http://127.0.0.1:8080/v1"}
]
```

`openai` is for an API that has both of OpenAI's, `chat-completions` for one that has only that, or whose Responses API is incomplete, such as llama.cpp's, and `api-key` for one that has Anthropic's. The first two serve the models that they list, or those in `models`, where `slug` is the account's own name for one:

```json
{"models": {"gpt-6": {"slug": "openai/gpt-6"}}}
```

## Name

The Yes album.
