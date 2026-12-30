-- | The text of what is laid out: the lines of a unit, and where their characters are.
module Hekhal.Internal.Layout.Lines (
    TextLine (..),
    linesOf,
    bottom,
    right,
    characters,
    characterUnder,
    textOf,
    itemsOf,
) where

import Data.Bifunctor (first)
import Data.List (mapAccumL)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Internal.Layout.Document (Block (..), moved)
import Hekhal.Internal.Layout.Node (Path, Piece (..))
import Hekhal.Internal.Shape (Fonts, offsets)
import Hekhal.Scene (Item (..), Rectangle (..), Run (..), Style (..))

-- | A line of a block: the block's path, the character of the block's text that it begins with, and its text, which has the line break if one ends it, but neither the hyphen of a word broken at its end nor the marker before it. Its place is from the top of its unit, its column is from where to where what it is of has room, and its number is that of its item there.
data TextLine = TextLine {unit :: Path, block :: Path, number :: Int, from :: Int, marker :: Text, text :: Text, place :: Rectangle, column :: (Double, Double), runs :: [Run]}

bottom, right :: TextLine -> Double
bottom line = line.place.top + line.place.height
right line = line.place.left + line.place.width

-- | The items of a unit, by number.
itemsOf :: [Piece] -> [(Int, Item)]
itemsOf pieces = zip [0 ..] [moved piece.left piece.top item | piece <- pieces, item <- piece.block.items]

linesOf :: (Path, [Piece]) -> [TextLine]
linesOf (unit, pieces) = concat (snd (mapAccumL ofPiece 0 pieces))
  where
    ofPiece number piece =
        ( number + length piece.block.items
        , concat (snd (mapAccumL (ofItem piece.path (piece.left, piece.left + piece.width)) 0 [(at, moved piece.left piece.top item) | (at, item) <- zip [number ..] piece.block.items]))
        )
    ofItem block column from = \case
        (number, Line{place, markers, runs = whole}) ->
            let (marker, runs) = first (foldMap (.text)) (splitAt markers whole)
                text = Text.dropWhileEnd (== '\xAD') (foldMap (.text) runs)
             in (from + Text.length text, [TextLine{unit, block, number, from, marker, text, place, column, runs}])
        _ -> (from, [])

-- | The text of a block, whose lines are given, without the line break at its end.
textOf :: [TextLine] -> Text
textOf = Text.dropEnd 1 . foldMap (.text)

-- | The left and the right edge of each character of a line but the line break.
characters :: Fonts -> TextLine -> [(Double, Double)]
characters fonts line = take (Text.length (Text.dropWhileEnd (== '\n') line.text)) (concatMap edges line.runs)
  where
    edges Run{left, style, text} = let places = map (left +) (offsets fonts style.size style text) in zip places (drop 1 places)

-- | The character of a line's block that is at a place across it, or the nearest one. An empty line has none.
characterUnder :: Fonts -> Double -> TextLine -> Maybe Int
characterUnder fonts across line = case characters fonts line of
    [] -> Nothing
    -- what is in one column of code isn't to the last bit, as the runs before it differ
    places -> Just (line.from + max 0 (length (takeWhile (<= across + 0.01) (map fst places)) - 1))
