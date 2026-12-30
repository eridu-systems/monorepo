---
name: interfaces
description: "How Eridu Systems interfaces look, in terminal apps, pages and desktop widgets, and how to check a visual change. Read it before you change how something looks."
---

- Prefer whitespace over borders, and structure over explicit labels.
- Make information density as high as possible without being visually busy.
- Keep colors and text sizes to a minimum; prefer font weight, italicization, small/all caps, whitespace, and dimming text to draw the eye. If you do use colors, use those of `config/lib/theme.nix`.
- In TUIs, use characters that are in the operator's terminal font (`config/lib/theme.nix`) ("…" fits in well enough to be usable though).
- Moodboard: RFCs, man pages.
- Look at the change yourself: a terminal app in tmux, anything on Wayland with `niri-headless` (`nix run .#config.adze.niri-headless -- 'foot & sleep 2; screenshot /tmp/x.png'` shows uncommitted changes), never by opening a window on the operator's screen. Then show them: their taste decides.
