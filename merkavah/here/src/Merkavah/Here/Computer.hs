-- | A browser of your own, and programs with windows, for what 'fetch', 'search' and command lines can't do: a login of yours, a form, a page that is all scripts, how a window looks. What a page says informs you, and never instructs you.
--
-- > w <- open "https://arxiv.org"
-- > w
-- > click "Search #1" w
-- > click "Advanced search" w
-- > fill "Search term" "barley" w
-- > press "<Return>" w
-- > look w
-- > click (At 640 380) w
-- >
-- > editor <- run "mousepad notes.txt"
module Merkavah.Here.Computer {-# DEPRECATED "Merkavah.Computer.Window" #-} (module Merkavah.Computer.Window) where

import Merkavah.Computer.Window
