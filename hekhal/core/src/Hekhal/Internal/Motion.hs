-- | The places in a text widget's text, and the motions that go between them ("Hekhal.Internal.Select" moves the selection).
module Hekhal.Internal.Motion (
    Lines,
    Pos (..),
    line,
    lineLength,
    lastRow,
    Edge (..),
    Find (..),
    Motion (..),
    edgeOfMove,
    flatten,
    toIndex,
    fromIndex,
) where

import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import Data.Text (Text)

import Data.Sequence qualified as Seq
import Data.Text qualified as T

-- | A text widget's text, a line at a time, of which there is always at least one.
type Lines = Seq Text

-- | A place in the text. Its column may be its line's length: there is the line break, which is a character too.
data Pos = Pos {row :: Int, col :: Int}
    deriving (Eq, Ord, Show)

-- | The line of the row, empty past the last.
line :: Lines -> Int -> Text
line ls r = fromMaybe "" (Seq.lookup r ls)

-- | The length of the line of the row.
lineLength :: Lines -> Int -> Int
lineLength ls = T.length . line ls

-- | The last row.
lastRow :: Lines -> Int
lastRow ls = Seq.length ls - 1

-- | The two ends of a selection: its first character and its last.
data Edge = LeftEdge | RightEdge
    deriving (Eq)

-- | f, t, F or T: which way they look along the line, and whether they stop short of what they find.
data Find = Find {forward :: Bool, till :: Bool}
    deriving (Eq)

-- | A move of the cursor or the selection.
data Motion
    = LeftChar
    | RightChar
    | DownLine
    | UpLine
    | NextWordStart
    | PrevWordStart
    | NextWordEnd
    | PrevWordEnd
    | LineStart
    | FirstNonBlank
    | LineEnd
    | -- | Vim's `%`.
      MatchingBracket
    | Seek Find Char
    deriving (Eq)

-- | The text as one string, its lines ended by line breaks, but for the last.
flatten :: Lines -> Text
flatten = T.intercalate "\n" . foldr (:) []

-- | The index of the character at a place.
toIndex :: Lines -> Pos -> Int
toIndex ls (Pos r c) = sum [T.length (line ls i) + 1 | i <- [0 .. r - 1]] + c

-- | The place of the character at an index, the last place the text has for one past it.
fromIndex :: Lines -> Int -> Pos
fromIndex ls = go 0
  where
    go r index
        | index <= len || r >= lastRow ls = Pos r (max 0 (min index len))
        | otherwise = go (r + 1) (index - len - 1)
      where
        len = lineLength ls r

-- | The end of the selection a motion moves: the right one if it goes forward, the left if it goes back, and the other if Alt asks.
edgeOfMove :: Motion -> Bool -> Edge
edgeOfMove motion opposite = case (goesForward motion, opposite) of
    (True, False) -> RightEdge
    (False, True) -> RightEdge
    _ -> LeftEdge

goesForward :: Motion -> Bool
goesForward = \case
    LeftChar -> False
    UpLine -> False
    PrevWordStart -> False
    PrevWordEnd -> False
    LineStart -> False
    FirstNonBlank -> False
    Seek find _ -> find.forward
    _ -> True
