-- | Miller columns: floating windows side by side below the status line, each the contents of what is selected in the one before it. Each is as tall as its contents need; the one the cursor is in is three sevenths of the screen wide and every other two sevenths, as many as fit, packed outwards from the cursor's: its parents to the left, what follows it to the right. Three columns of two, three and two sevenths fill the screen; with fewer, the rest of the screen is blank.
module Hekhal.Miller (
    Column (..),
    preview,
    followers,
    columns,
    innerSize,
) where

import Data.Text (Text)

import Hekhal.Floating (FloatingWindow (..))

import Hekhal.Terminal.Widget (Widget (..), stack)
import Hekhal.Text (Flow (..), TextWidget (..), textWidget)
import Hekhal.View (Rectangle (..))
import Hekhal.Window (Window, viewing, windowScroll)

-- | A column: its title, what it shows and the cursor in it.
data Column = Column {title :: Text, tree :: Widget, cursor :: Window}

-- | A column of one text, laid out as the flow says, which the cursor is not in.
preview :: Text -> Flow -> Text -> Column
preview title flow text = Column title (stack True [Leaf (textWidget flow False text){gutter = 0}]) viewing

-- | How many columns the screen shows to the right of the cursor's, when that many columns lie to its left.
followers :: Int -> Int
followers lefts = if lefts >= 1 then 1 else 2

shown :: Int -> Int -> [(Int, Int)]
shown focused count = [(i, if i == focused then 3 else 2) | i <- [focused - leftTaken .. focused + rightTaken]]
  where
    left = focused
    right = count - 1 - focused
    rightTaken = min right (followers left)
    leftTaken = min left (2 - rightTaken)

rectangles :: Int -> Int -> Int -> [Column] -> [(Int, Rectangle)]
rectangles width height focused cols = go 0 (shown focused (length cols))
  where
    go _ [] = []
    go sevenths ((i, size) : rest) = [(i, Rectangle left 1 (right - left) (tall col (right - left))) | col <- take 1 (drop i cols)] <> go sevenths' rest
      where
        sevenths' = sevenths + size
        left = width * sevenths `div` 7
        right = width * sevenths' `div` 7
    tall col w = min (max 3 (height - 1)) (contentRows col (max 1 (w - 2)) + 2)
    contentRows col innerWidth = maybe 1 (\(_, _, content) -> max 1 content) (windowScroll col.tree innerWidth (height * 1000) col.cursor)

-- | The columns as floats from the second row of a screen of the width and height, the one at the index `focused` is the one the cursor is in.
columns :: Int -> Int -> Int -> [Column] -> [FloatingWindow]
columns width height focused cols = [FloatingWindow col.title rectangle col.tree col.cursor | (i, rectangle) <- rectangles width height focused cols, col <- take 1 (drop i cols)]

-- | The width and the height that the window of the column at the index is drawn in inside its border, which keys that move in it are given.
innerSize :: Int -> Int -> Int -> [Column] -> Int -> (Int, Int)
innerSize width height focused cols index = case lookup index (rectangles width height focused cols) of
    Just rectangle -> (max 1 (rectangle.width - 2), max 1 (rectangle.height - 2))
    Nothing -> (1, 1)
