-- | What a window says and what can be done there, for screen readers and for programs that use it by its words. It follows from the lines of its scene, so that no page says it by itself.
module Hekhal.Internal.Heard (
    Heard (..),
    Control (..),
    Stretch (..),
    Unit (..),
    heardIn,
    stretchesOf,
    saying,
) where

import Data.Function (on)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Semigroup (sconcat)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Internal.Dent (ticked)
import Hekhal.Scene (Item (..), Lead (..), Pane (..), Rectangle (..), Run (..), Style (wet), inWindow, written)

data Heard
    = -- | An entry of a log.
      Entry (NonEmpty Heard)
    | Paragraph (NonEmpty Heard)
    | -- | Text that is only read, and whether it is about something that goes on now.
      Said Bool (NonEmpty Stretch)
    | -- | What a click does something at, by its words.
      Control Control Text (NonEmpty Stretch)
    | -- | Text to edit, by what is said before it.
      Field Text (NonEmpty Stretch)
    deriving (Eq, Show)

data Control = Link Text | Button | Checkbox Bool
    deriving (Eq, Show)

-- | Some of a line: the number of its item in the pane, how many characters of the line are before it, and its place in the window.
data Stretch = Stretch {item, before :: Int, runs :: [Run], place :: Rectangle}
    deriving (Eq, Show)

-- | What is in sight of a paragraph and of what stands beside that, each by the numbers of its items, and the entry of a log that it is in.
data Unit = Unit {entry :: Maybe [Int], pieces :: [[Int]]}
    deriving (Eq, Show)

-- | What a pane says. Without any units each of its lines is a paragraph.
heardIn :: [Unit] -> Pane -> [Heard]
heardIn units pane = concatMap entryOf (NonEmpty.groupBy isOneEntry (foldr joined [] (if null units then [Unit Nothing [[number]] | (number, _) <- written pane] else units)))
  where
    isOneEntry one other = isJust one.entry && one.entry == other.entry
    entryOf those@(first :| _) = case mapMaybe paragraphOf (NonEmpty.toList those) of
        one : others | isJust first.entry -> [Entry (one :| others)]
        paragraphs -> paragraphs
    -- a text to edit is one, whatever paragraphs it has
    joined one = \case
        Unit{pieces = [more]} : rest | piece : others <- reverse one.pieces, Just slot <- slotOf piece, maybe False (isSame slot) (slotOf more) -> one{pieces = reverse others <> [piece <> more]} : rest
        rest -> one : rest
    slotOf numbers = listToMaybe [place | number <- numbers, Just (Slot place) <- [Map.lookup number pane.items]]
    isSame one other = abs (one.top - other.top) < 0.5 && abs (one.left - other.left) < 0.5
    paragraphOf unit = Paragraph <$> NonEmpty.nonEmpty (snd (mapAccumL named "" (labelled (tidied (concatMap partsOf unit.pieces)))))
    partsOf numbers
        | isJust (slotOf numbers) = [Field "" (unbroken some) | Just some <- [NonEmpty.nonEmpty (map snd stretches)]]
        | otherwise = [partOf key (snd <$> group) | group@((key, _) :| _) <- NonEmpty.groupBy ((==) `on` fst) stretches]
      where
        stretches = [((first.lead, first.style.wet), stretch) | number <- numbers, Just line@Line{} <- [Map.lookup number pane.items], stretch@Stretch{runs = first : _} <- stretchesIn number line]
    partOf (lead, isWet) those = case lead of
        Nothing -> Said isWet those
        Just (To address) -> Control (Link address) (saying those) those
        Just Acts | Just isOn <- ticked (saying those) -> Control (Checkbox isOn) (Text.strip (Text.drop 1 (saying those))) those
        Just Acts -> Control Button (saying those) those
    -- what is between two things is with the first
    tidied = \case
        one : Said _ blank : rest | saying blank == "" -> tidied (with blank one : rest)
        one : rest -> one : tidied rest
        [] -> []
    -- what is said after a box is what it is for
    labelled = \case
        Control box@(Checkbox _) "" those : Said False words' : rest -> Control box (saying words') (those <> words') : labelled rest
        one : rest -> one : labelled rest
        [] -> []
    named said = \case
        Control kind "" those -> (said, Control kind said those)
        Field _ those -> (said, Field said those)
        one@(Said _ those) -> (saying those, one)
        one -> (said, one)
    with more = \case
        Said isWet those -> Said isWet (those <> more)
        Control kind words' those -> Control kind words' (those <> more)
        Field words' those -> Field words' (those <> more)
        one -> one
    stretchesIn number line = go 0 (NonEmpty.groupBy ((==) `on` \run -> (run.lead, run.style.wet)) line.runs)
      where
        go before = \case
            [] -> []
            group@(first :| _) : rest ->
                let end = maybe (line.place.left + line.place.width) (.left) (listToMaybe (map NonEmpty.head rest))
                    runs = if null rest then unhyphened (NonEmpty.toList group) else NonEmpty.toList group
                 in Stretch{item = number, before, runs, place = inWindow pane (Rectangle first.left line.place.top (max 0 (end - first.left)) line.place.height)} : go (before + sum (Text.length . (.text) <$> group)) rest
    -- a word that is broken at the end of a line isn't in what is said
    unhyphened = endingIn (Text.dropWhileEnd (== '\xAD'))
    -- what is under a text to edit is on a line of its own, and that isn't in the text
    unbroken those = case NonEmpty.reverse those of
        Stretch{item, before, runs, place} :| others -> NonEmpty.reverse (Stretch{item, before, runs = endingIn (\text -> fromMaybe text (Text.stripSuffix "\n" text)) runs, place} :| others)
    endingIn change runs = case reverse runs of
        Run{left, style, text, lead} : others -> reverse (Run{left, style, text = change text, lead} : others)
        [] -> []

-- | All that it is written in.
stretchesOf :: Heard -> NonEmpty Stretch
stretchesOf = \case
    Entry inside -> sconcat (stretchesOf <$> inside)
    Paragraph inside -> sconcat (stretchesOf <$> inside)
    Said _ those -> those
    Control _ _ those -> those
    Field _ those -> those

-- | The words of it.
saying :: NonEmpty Stretch -> Text
saying = Text.unwords . Text.words . foldMap (foldMap (.text) . (.runs))
