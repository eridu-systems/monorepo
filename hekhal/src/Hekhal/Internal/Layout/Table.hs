-- | Rows of cells in columns two apart. Columns shrink, widest first, to fit, and their cells wrap. They keep whole the longest words they can: if not every column's longest, then those of all columns up to some length.
module Hekhal.Internal.Layout.Table (
    columnWidths,
    tableRow,
) where

import Data.List (transpose, zip4, (!?))
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as Text

import Hekhal.Cell (Cell (..), Layout, rowWidth, textWidth)

-- | How wide each column is, for rows of cells, in a width.
columnWidths :: Int -> [[Text]] -> [Int]
columnWidths width rows = widths
  where
    columns = maximum (0 : map length rows)
    padded = map (\row -> take columns (row <> repeat "")) rows
    column measure = [maximum (0 : map (measure . fromMaybe "" . (!? c)) padded) | c <- [0 .. columns - 1]]
    naturals = column textWidth
    longestWords = column (\cell -> maximum (0 : map textWidth (Text.words cell)))
    available = width - 2 * (columns - 1)
    floorsUpTo k = map (max 1 . min k) longestWords
    floors = floorsUpTo (last (0 : takeWhile ((<= available) . sum . floorsUpTo) [1 .. maximum (0 : longestWords)]))
    widths = last (floors : takeWhile ((<= available) . sum) [zipWith max floors (map (min limit) naturals) | limit <- [1 .. maximum (0 : naturals)]])

-- | The rows of cells of a row of a table, each cell laid out to its column's width by the layout of that column: the cells' characters are those of the row's text, which is the cells with a space between, so the columns of the cells are shifted by where each cell starts in it.
tableRow :: [Layout] -> [Int] -> [Text] -> [[Cell]]
tableRow layouts widths cells = map (intercalateGap . map fst) (transpose filled)
  where
    starts = scanl (\offset cell -> offset + Text.length cell + 1) 0 cells
    laid = [map (map (\c -> c{column = (+ start) <$> c.column})) (layout w cell) | (layout, w, cell, start) <- zip4 layouts widths cells starts]
    height = maximum (1 : map length laid)
    filled = [[(padded w row, ()) | row <- take height (rows <> repeat [])] | (w, rows) <- zip widths laid]
    padded w row = row <> replicate (w - rowWidth row) (Cell ' ' Nothing)
    intercalateGap = foldr1' (\a b -> a <> [Cell ' ' Nothing, Cell ' ' Nothing] <> b)
    foldr1' f xs = if null xs then [] else foldr1 f xs
