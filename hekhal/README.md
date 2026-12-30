# Hekhal

UI toolkit for windows and terminals.

A page is a value and how it is stored. You describe what it shows and what can be done with it, not how it looks:

```haskell
data Task = Task {title :: Text, done :: Bool} deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Task) where
    shown task = Some (Row (Share 1 (Checkbox task.done), Share 9 (Editable task.title)))
    actions task = action "finish" [task.done $= True]

main = hekhal (defaultHekhal <> pages (\link -> if link == "task" then Just mine else Nothing) <> startAt "task" <> key "f" "finish")
  where
    mine = Page{start = Task "fix the ink" False, world = mempty}
```

- Undo for everything, even after a restart
- Vim keys, mouse and screen readers
- Configured in Haskell, like xmonad

- `core`: layout, cursor and motions
- `native`: windows (SDL, Vulkan, AccessKit)
- `formula`: LaTeX's formulas as glyphs and rules, which nothing draws yet (RaTeX)
- `android`: the start of an Android app
- the top directory: terminals, and the shell

## Name

Hebrew for palace: the heavenly ones that Jewish mystics visited in their merkavah.
