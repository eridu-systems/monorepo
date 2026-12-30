-- | A tree of widgets, as an app describes what it shows: a grid of rows of widgets, each a grid or text. Nothing in it changes as the cursor moves; where the cursor is, what is selected and how far a grid is scrolled are the window's (`Hekhal.Window`), which goes by the identities of the rows.
module Hekhal.Terminal.Widget (
    Widget (..),
    Grid (Grid),
    Row,
    keyedRow,
    positional,
    stack,
    Identity (..),
    Heights (..),
    naturalHeight,
    heightsAt,
    splitWidth,
    columnCount,
    gapBetween,
    trailingGap,
    collapsedRow,
    Coordinates (..),
    Path,
    Focus (..),
    focusPath,
    widgetAt,
    rowIndex,
) where

import Control.Monad (when)
import Data.Array.ST (newArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, bounds, listArray, (!))
import Data.List (findIndex, (!?))
import Data.String (IsString (..))
import Data.Text (Text)
import GHC.Records (HasField (..))

import Data.Text qualified as Text

import Hekhal.Internal.Memo (Table, at, tabulate)
import Hekhal.Text (Collapse (..), TextWidget (..), naturalRows)

-- | What an app calls a row by, so that the cursor, selections and scrolling stay with the row when rows come and go around it: a number, or a name. Two rows of a grid have different identities.
data Identity = Number Int | Name Text
    deriving (Eq, Ord, Show)

instance IsString Identity where
    fromString = Name . Text.pack

-- | Text, or a grid of widgets.
data Widget = Leaf TextWidget | Branch Grid

-- | Rows of widgets, which remember how tall they all are at each width they have been asked about, each row side by side across the grid's width, the rows one below the other; the widgets of a column are as wide as one another, whichever rows have a widget in it, as wide as the grid's width shared among as many columns as its longest row has widgets. A grid that `scrolls` is as tall as it is given, and shows its rows from where the window has scrolled it. A `spaced` one has a blank line before and after each row, but between two rows of collapsed texts, which stack, and at the grid's edges next to a collapsed one.
data Grid = MkGrid {gridRows :: [Row], gridScrolls :: Bool, gridSpaced :: Bool, gridHeights :: Table (Maybe Heights)}

pattern Grid :: [Row] -> Bool -> Bool -> Grid
pattern Grid rows scrolls spaced <- MkGrid rows scrolls spaced _
    where
        Grid rows scrolls spaced = grid
          where
            grid = MkGrid rows scrolls spaced (tabulate (heightsFor grid))

{-# COMPLETE Grid #-}

instance HasField "rows" Grid [Row] where
    getField = (.gridRows)

instance HasField "scrolls" Grid Bool where
    getField = (.gridScrolls)

instance HasField "spaced" Grid Bool where
    getField = (.gridSpaced)

-- | A row of widgets and its identity, which remembers how tall it is at each width it has been asked about. An app that keeps its rows between frames has them measured once.
data Row = MkRow {rowIdentity :: Identity, rowWidgets :: [Widget], rowNatural :: Table (Maybe Int)}

instance HasField "key" Row Identity where
    getField = (.rowIdentity)

instance HasField "widgets" Row [Widget] where
    getField = (.rowWidgets)

-- | A row of the widgets.
keyedRow :: Identity -> [Widget] -> Row
keyedRow identity widgets = MkRow identity widgets (tabulate (\key -> measured (key `mod` tableWidths) (key `div` tableWidths) widgets))

tableWidths :: Int
tableWidths = 65536

measured :: Int -> Int -> [Widget] -> Maybe Int
measured width columns widgets = (\each -> maximum (0 : each)) <$> traverse (uncurry naturalHeight) (zip (splitWidth width columns) widgets)

-- | Rows identified by their position, for a grid whose rows never come or go.
positional :: [[Widget]] -> [Row]
positional rows = zipWith (keyedRow . Number) [0 ..] rows

-- | A grid of one widget in each row, identified by position.
stack :: Bool -> [Widget] -> Widget
stack scrolls widgets = Branch (Grid (positional [[widget] | widget <- widgets]) scrolls False)

-- | How tall each row of a grid is when nothing limits its height, whether it is a row of collapsed texts (kept for a spaced grid only), where each starts (a row's gap before it counted in), as arrays; and how tall the whole is.
data Heights = Heights {rowTops :: !(UArray Int Int), rowHeights :: !(UArray Int Int), rowsCollapsed :: !(UArray Int Bool), wholeHeight :: !Int}
    deriving (Eq, Show)

heightsFrom :: Bool -> UArray Int Int -> UArray Int Bool -> Heights
heightsFrom spaced each collapsed = Heights tops each collapsed whole
  where
    count = snd (bounds each) + 1
    gap i = gapBetween spaced (i == 0 || collapsed ! (i - 1)) (collapsed ! i)
    tops = runSTUArray do
        array <- newArray (0, count - 1) 0
        let fill i end = when (i < count) do
                let top = end + gap i
                writeArray array i top
                fill (i + 1) (top + each ! i)
        fill 0 0
        pure array
    whole
        | count == 0 = 0
        | otherwise = tops ! (count - 1) + each ! (count - 1) + trailingGap spaced (collapsed ! (count - 1))

-- | The heights of the rows of a grid at a width, or nothing if some row has a grid that scrolls in it, which is as tall as it is given.
heightsAt :: Int -> Grid -> Maybe Heights
heightsAt width grid = at grid.gridHeights width

heightsFor :: Grid -> Int -> Maybe Heights
heightsFor grid width = do
    let columns = columnCount grid
    each <- traverse (\r -> at r.rowNatural (columns * tableWidths + min (tableWidths - 1) width)) grid.rows
    let count = length each
    pure (heightsFrom grid.spaced (listArray (0, count - 1) each) (listArray (0, count - 1) [grid.spaced && collapsedRow r.widgets | r <- grid.rows]))

-- | How tall the widget is at a width when nothing limits its height, or nothing if it is, or has in it, a grid that scrolls.
naturalHeight :: Int -> Widget -> Maybe Int
naturalHeight width = \case
    Leaf text -> Just (naturalRows width text)
    Branch grid
        | grid.scrolls -> Nothing
        | otherwise -> (.wholeHeight) <$> heightsAt width grid

-- | How many columns a grid has: the widgets in its longest row.
columnCount :: Grid -> Int
columnCount grid = maximum (1 : map (length . (.widgets)) grid.rows)

-- | Whether a row is made of collapsed texts alone, or of grids that start with one, which stack.
collapsedRow :: [Widget] -> Bool
collapsedRow widgets = not (null widgets) && all isCollapsed widgets
  where
    isCollapsed = \case
        Leaf text -> text.collapse == Collapsed && not text.spread
        Branch grid -> case grid.rows of
            r : _ | Leaf text : _ <- r.widgets -> text.collapse == Collapsed && not text.spread
            _ -> False

-- | A width shared among that many widgets side by side, the first getting what does not divide.
splitWidth :: Int -> Int -> [Int]
splitWidth width count = [each + fromEnum (i < extra) | i <- [0 .. count - 1]]
  where
    (each, extra) = width `divMod` max 1 count

-- | The blank lines between a row and the one before it in a grid (the grid's top, for the first row, counts as a collapsed row), given whether the grid is spaced and whether each is a row of collapsed texts: none unless the grid is spaced, and none between two rows of collapsed texts, which stack.
gapBetween :: Bool -> Bool -> Bool -> Int
gapBetween spaced previous current = if spaced && not (previous && current) then 1 else 0

-- | The blank lines after the last row of a grid, given whether the grid is spaced and whether the row is a row of collapsed texts.
trailingGap :: Bool -> Bool -> Int
trailingGap spaced lastCollapsed = if spaced && not lastCollapsed then 1 else 0

-- | The identity of a row and the column of a widget in it.
data Coordinates = Coordinates Identity Int
    deriving (Eq, Ord, Show)

-- | The coordinates to follow from the root to a widget.
type Path = [Coordinates]

-- | Where the cursor is: on a widget, or in the text of a leaf, where it is a selection.
data Focus = OnWidget Path | InText Path
    deriving (Eq, Show)

-- | The path that the focus is on.
focusPath :: Focus -> Path
focusPath (OnWidget path) = path
focusPath (InText path) = path

-- | The position of the row with the identity in a grid, which is the first, if more than one has it.
rowIndex :: Identity -> Grid -> Maybe Int
rowIndex identity grid = findIndex ((== identity) . (.key)) grid.rows

-- | The widget at the path.
widgetAt :: Path -> Widget -> Maybe Widget
widgetAt [] widget = Just widget
widgetAt (Coordinates identity c : rest) (Branch grid)
    | Just r <- rowIndex identity grid >>= (grid.rows !?), Just child <- r.widgets !? c = widgetAt rest child
widgetAt _ _ = Nothing
