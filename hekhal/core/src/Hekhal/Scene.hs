-- | What a window draws: panes of placed text and rectangles, in the units the text was measured in.
module Hekhal.Scene (
    Scene (..),
    Pane (..),
    Frame (..),
    Item (..),
    Run (..),
    Lead (..),
    Style (..),
    Face (..),
    Weight (..),
    Ink (..),
    Rectangle (..),
    Caret (..),
    inWindow,
    footIn,
    forced,
    written,
) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word8)

-- | The panes, each drawn over those of lower numbers.
data Scene = Scene {panes :: Map Int Pane, caret :: Maybe Caret}
    deriving (Eq, Show)

-- | An item keeps its number for as long as it is in the pane, wherever it is scrolled to.
data Pane = Pane {frame :: Frame, items :: Map Int Item}
    deriving (Eq, Show)

-- | Where a pane is in the window and how far down it is scrolled. Its items are placed from its own top left corner, unscrolled. The name is for screen readers.
data Frame = Frame {name :: Text, place :: Rectangle, scrolled :: Double}
    deriving (Eq, Show)

-- | A line of text, whose baseline is measured from the top of the pane, or a filled rectangle, which is under every line. So many of a line's first runs are the marker of a list's item, which stands before the text.
data Item
    = Line {place :: Rectangle, baseline :: Double, markers :: Int, runs :: [Run]}
    | Fill Rectangle Ink
    | -- | A sheet with its upper edge at the top of this is over what is above, with a shadow that is so strong, up to 1.
      Shadow Rectangle Double
    | -- | A text to edit is all of this, a part of which is in the pane.
      Slot Rectangle
    | -- | What is chosen, a rectangle for each of its lines. It lies over the text.
      Glass [Rectangle]
    | -- | What was chosen where the cursor isn't now.
      Trace [Rectangle]
    | -- | What floats over the text, under its own lines, and what it came out of, if anything.
      Floating Rectangle (Maybe Rectangle)
    deriving (Eq, Show)

-- | Text in one style, from its left edge, and what a click on it does, if anything. The runs of a line, joined, are the line's text, with the spaces between them and the line break if one ends it.
data Run = Run {left :: Double, style :: Style, text :: Text, lead :: Maybe Lead}
    deriving (Eq, Show)

-- | It goes to an address, or does what can be done with the thing that the text is of. What has one is in a dent, "Hekhal.Internal.Dent".
data Lead = To Text | Acts
    deriving (Eq, Show)

-- | The size is that of the em. What is wet is about something that goes on now, which a screen reader is told. The ground is what its line is filled with behind it.
data Style = Style {face :: Face, size :: Double, weight :: Weight, italic :: Bool, underline :: Bool, struck, wet :: Bool, ink :: Ink, ground :: Maybe Ink}
    deriving (Eq, Ord, Show)

data Face = Prose | Code
    deriving (Bounded, Enum, Eq, Ord, Show)

data Weight = Thin | Regular | Bold
    deriving (Bounded, Enum, Eq, Ord, Show)

-- | A colour by what it is for, which the look has, or one that a program on a terminal asked for.
data Ink = Foreground | Background | Muted | Accent | Indexed Word8 | RGB Word8 Word8 Word8
    deriving (Eq, Ord, Show)

data Rectangle = Rectangle {left :: Double, top :: Double, width :: Double, height :: Double}
    deriving (Eq, Ord, Show)

-- | Before which character of which line the cursor is: where input methods and screen readers look.
data Caret = Caret {pane :: Int, item :: Int, character :: Int}
    deriving (Eq, Show)

-- | Where a place in a pane is in the window.
inWindow :: Pane -> Rectangle -> Rectangle
inWindow pane (Rectangle left top width height) = Rectangle (left + pane.frame.place.left) (top + pane.frame.place.top - pane.frame.scrolled) width height

-- | How far down the window an item of a pane ends.
footIn :: Pane -> Item -> Double
footIn pane = \case
    Line{place} -> below place
    Fill place _ -> below place
    Shadow place _ -> below place
    Slot place -> below place
    Glass places -> maximum (0 : map below places)
    Trace places -> maximum (0 : map below places)
    Floating place _ -> below place
  where
    below place = let there = inWindow pane place in there.top + there.height

-- | The numbers and items of a pane's lines, from top to bottom, which their numbers don't tell.
written :: Pane -> [(Int, Item)]
written pane = map snd (sortOn fst [((place.top, place.left), (number, line)) | (number, line@Line{place}) <- Map.toList pane.items])

-- | Works out all of what is placed.
forced :: Scene -> ()
forced scene = foldr (\pane rest -> foldr (\item -> seq (item == item)) rest pane.items) () scene.panes
