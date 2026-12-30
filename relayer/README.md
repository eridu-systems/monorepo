# Relayer

Load balancer for AI accounts. Add any Claude, Gemini and ChatGPT subscriptions, and use them all through one API, which is Anthropic's Messages API.

- Claude runs through Claude Code and Gemini through Antigravity, both patched ([`nix/`](../nix)) so that the model sees only what you sent. ChatGPT is called directly.
- Sessions stay open between requests, so prompt caching works.
- Requests go to the account with the cached conversation, or the most usage left.

Named after the Yes album.
