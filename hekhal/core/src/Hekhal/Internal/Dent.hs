-- | Dents in the page. Whatever something can go into has one: what a click does something at, and text to edit. They take no height, so that a line with one is as high as any other, and no room beside it: what stands there is where it would be without.
module Hekhal.Internal.Dent (
    Link (..),
    linksOf,
    ticked,
    slotsIn,
    slotOutline,
    glassIn,
) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Scene (Item (..), Lead, Pane (..), Rectangle (..), Run (..), Style (..))

-- | What a click does something at: where its text is, the outline of its dent, and what the click does.
data Link = Link {place, outline :: Rectangle, lead :: Lead}
    deriving (Eq, Show)

-- | The links of a line.
linksOf :: Item -> [Link]
linksOf = \case
    Line{place, baseline, runs} -> links [] runs
      where
        links before = \case
            [] -> []
            first : rest ->
                let (same, others) = span ((== first.lead) . (.lead)) rest
                    end = maybe (place.left + place.width) (.left) (listToMaybe others)
                    text = Rectangle first.left place.top (end - first.left) place.height
                    (left, right') = (beside Text.takeEnd (\blank _ -> first.left - blank.left) before, beside Text.take (\_ next -> next.left - end) others)
                 in [Link{place = text, outline = if isJust (ticked first.text) then box first else Rectangle (text.left - left) (text.top + 0.5) (text.width + left + right') (text.height - 1), lead} | Just lead <- [first.lead]] <> links (reverse (first : same) <> before) others
        -- how far a dent goes into the space at a side, of which there is half for each of two, given the runs from there on
        beside nearest between = \case
            blank : next : _ | Text.strip blank.text == "", isJust next.lead -> max 0 (min (reach blank) (between blank next / 2 - 0.5))
            next : _
                | next.text == "\n" -> outer
                | Text.strip (nearest 1 next.text) == "" -> reach next
                | isJust next.lead -> 0
                | otherwise -> 1
            -- nothing is there
            [] -> outer
        reach run = 0.2 * run.style.size
        -- as high as a capital, and around the middle of one, and of the sign, which is half as wide as the text's size
        box run = let side = 0.875 * run.style.size in Rectangle (run.left + 0.25 * run.style.size - side / 2) (baseline - 0.36 * run.style.size - side / 2) side side
    _ -> []

-- | Whether the checkbox is ticked that words begin with, if they do. Only that is in a dent then, and all of the words are for a click.
ticked :: Text -> Maybe Bool
ticked text = case Text.take 1 text of
    "☑" -> Just True
    "☐" -> Just False
    _ -> Nothing

-- | How far around what is written glass goes, and a dent where nothing else is.
outer :: Double
outer = 6

-- | Each text to edit that a pane has a part of, with its room.
slotsIn :: Pane -> [Rectangle]
slotsIn pane = nub [place | Slot place <- Map.elems pane.items]

slotOutline :: Rectangle -> Rectangle
slotOutline (Rectangle left top width height) = Rectangle (left - outer) (top + 1) (width + 2 * outer) (height - 2)

-- | Glass over places of a pane, with some room around what is written, and with no gap in a line that is less than the line's height. What is over nothing but what is in a dent fills that.
glassIn :: Pane -> [Rectangle] -> [Rectangle]
glassIn pane = map (\place -> fromMaybe (widened place) (dentOf place)) . bridged
  where
    dentOf place = listToMaybe ([slotOutline slot | slot <- slotsIn pane, abs (slot.left - place.left) < 1.5, abs (slot.width - place.width) < 3, slot.top < place.top + 1, bottom place < bottom slot + 1] <> linkOf place)
    linkOf place = case ([link | line <- lines', link <- linksOf line, link.place `meets` place], [() | line <- lines', plain <- plains line, plain `meets` place]) of
        ([link], []) | link.place.left > place.left - 1, right link.place < right place + 1 -> [link.outline]
        _ -> []
      where
        lines' = [line | line@Line{} <- Map.elems pane.items, line.place `meets` place]
    plains line = [Rectangle run.left line.place.top (end - run.left) line.place.height | (run, end) <- zip line.runs (map (.left) (drop 1 line.runs) <> [right line.place]), isNothing run.lead, not (Text.null (Text.strip run.text))]
    meets one other = min (right one) (right other) - max one.left other.left > 0.5 && min (bottom one) (bottom other) - max one.top other.top > one.height / 2
    bridged = \case
        one : other : rest | abs (one.top - other.top) < 0.5, let gap = other.left - right one, gap >= 0, gap < one.height -> bridged (Rectangle one.left one.top (right other - one.left) one.height : rest)
        one : rest -> one : bridged rest
        [] -> []
    right place = place.left + place.width
    bottom place = place.top + place.height

-- | What is as thin as a caret stays so.
widened :: Rectangle -> Rectangle
widened (Rectangle left top width height) = let by = max 0 (min outer ((width - 3) / 2)) in Rectangle (left - by) (top - by / 3) (width + 2 * by) (height + 2 * by / 3)
