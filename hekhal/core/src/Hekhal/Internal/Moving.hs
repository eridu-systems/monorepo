-- | What moves by itself in a window: the glass, the mercury, the mouse's cursor, the pages and what is written on them.
module Hekhal.Internal.Moving (
    Moving (..),
    still,
    aimed,
    forced,
    overtaken,
    pointed,
    advanced,
    resting,
) where

import Hekhal.Internal.Ink (Ink)
import Hekhal.Internal.Ink qualified as Ink
import Hekhal.Internal.Mercury (Windows)
import Hekhal.Internal.Mercury qualified as Mercury
import Hekhal.Internal.Native (Leaf)
import Hekhal.Internal.Pointer (Pointer)
import Hekhal.Internal.Pointer qualified as Pointer
import Hekhal.Internal.Slosh (Slosh)
import Hekhal.Internal.Slosh qualified as Slosh
import Hekhal.Internal.Turn (Turn)
import Hekhal.Internal.Turn qualified as Turn
import Hekhal.Scene (Caret, Scene)

data Moving = Moving {slosh :: Slosh, windows :: Windows, pointer :: Maybe Pointer, turn :: Turn, ink :: Ink}

still :: Moving
still = Moving Slosh.still Mercury.none Nothing Turn.none Ink.none

-- | On its way to where the scene has it. New text shines for so many seconds, but not where somebody types.
aimed :: Double -> Maybe Caret -> Leaf -> Scene -> Moving -> Moving
aimed dries caret leaf scene now = Moving (Slosh.aimed more scene (if Turn.crosses leaf now.turn then Slosh.crossed scene now.slosh else now.slosh)) (Mercury.aimed more scene now.windows) (Pointer.onward scene <$> now.pointer) (Turn.aimed leaf scene now.turn) (Ink.aimed dries caret leaf scene ink)
  where
    more = Ink.saysMore leaf ink
    -- what a page is loaded with while it comes in is what it shows first
    ink = if Turn.isLoading now.turn then Ink.none else now.ink

-- | The same, with all that takes long to work out worked out.
forced :: Moving -> Moving
forced now = Ink.forced now.ink `seq` now

-- | What was aimed at a scene from what was there so many seconds ago, as it is by now, with the mouse's cursor as it has moved in what is there.
overtaken :: Scene -> Double -> Moving -> Moving -> Moving
overtaken scene seconds now there = (advanced seconds there{pointer = Nothing}){pointer = Pointer.onward scene <$> now.pointer}

-- | With the mouse at a place over the scene, or nowhere.
pointed :: Scene -> Pointer.Grip -> Maybe (Double, Double) -> Moving -> Moving
pointed scene grip place now = now{pointer = (\at -> Pointer.pointedAt scene grip at now.pointer) <$> place}

-- | So many seconds later.
advanced :: Double -> Moving -> Moving
advanced seconds now = Moving (Slosh.advanced (\number -> if Mercury.growing windows number then Mercury.placeOf windows number else Nothing) seconds now.slosh) windows (Pointer.advanced seconds <$> now.pointer) (Turn.advanced seconds now.turn) (Ink.advanced seconds now.ink)
  where
    windows = Mercury.advanced seconds now.windows

resting :: Moving -> Bool
resting now = Slosh.resting now.slosh && Mercury.resting now.windows && all Pointer.resting now.pointer && Turn.resting now.turn && Ink.resting now.ink
