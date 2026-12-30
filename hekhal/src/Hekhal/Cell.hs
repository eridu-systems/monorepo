-- | The cells a line of text is laid out in. Every character of the line is in some cell, so a layout never hides text; it may add cells that show no character of the line, such as the hyphen ending a row.
module Hekhal.Cell (
    Cell (..),
    Layout,
    characterWidth,
    rowWidth,
    textWidth,
    locate,
) where

import Data.List (findIndex, (!?))
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)

import Data.Text qualified as Text

import Hekhal.Internal.Width (characterWidth)

-- | A character on screen, and the column of the line it is the character of.
data Cell = Cell {character :: Char, column :: Maybe Int}
    deriving (Show)

-- | Rows of cells, at most as wide as the width, for one line of text.
type Layout = Int -> Text -> [[Cell]]

-- | The columns that the text takes.
textWidth :: Text -> Int
textWidth = sum . map characterWidth . Text.unpack

-- | The columns that the cells take.
rowWidth :: [Cell] -> Int
rowWidth = sum . map (characterWidth . (.character))

-- | The row and the x of a column of the line. A column no cell shows, a space a row broke at or the line's end, is just past the end of its row.
locate :: [[Cell]] -> Int -> (Int, Int)
locate rows wanted = (rowIndex, fromMaybe (rowWidth row) (offsetIn row))
  where
    rowIndex = maybe 0 fst (listToMaybe (reverse (filter ((<= wanted) . snd) (zip [0 ..] firstColumns))))
    firstColumns = map (fromMaybe 0 . listToMaybe . mapMaybe (.column)) rows
    row = fromMaybe [] (rows !? rowIndex)
    offsetIn cells = (\index -> rowWidth (take index cells)) <$> findIndex ((== Just wanted) . (.column)) cells
