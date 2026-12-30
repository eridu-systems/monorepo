-- | Where a widget tree puts its widgets, and the rows its text is laid out in, at a width and height.
module Hekhal.Internal.Arrange (
    Placed (..),
    Body (..),
    arrange,
    LaidLine (..),
    placedAt,
    textRows,
    Scroll (..),
    scrollLines,
    scrollOf,
    scrollTo,
    endOf,
    isPastEnd,
) where

import Data.Array.Unboxed (bounds, (!))
import Data.List (unsnoc, (!?))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)

import Data.Map.Strict qualified as Map

import Hekhal.Cell (Cell (..))
import Hekhal.Internal.Render (LaidLine (..))
import Hekhal.Terminal.Widget
import Hekhal.Text
import Hekhal.View (Rectangle (..))

-- | A widget's rectangle in the content of the grid it is in, which scrolling doesn't move.
data Placed = Placed {rectangle :: Rectangle, body :: Body}

-- | What a widget's rows show. A grid's `children` are worked out when asked for, so a grid of many rows costs only what is looked at; `rowAt` is the first of them that ends below a given row of the grid's content, and `rowTop` is where a row starts.
data Body
    = -- | Each line of the text shown: its rows, and the emphasis of its columns.
      PlacedLeaf [LaidLine]
    | PlacedGrid {contentHeight :: Int, children :: [[Placed]], rowAt :: Int -> Int, rowTop :: Int -> Int}

-- | The rows of the body, as cells.
textRows :: Body -> [[Cell]]
textRows (PlacedLeaf laid) = concatMap (.displayRows) laid
textRows _ = []

layoutLines :: Int -> TextWidget -> [LaidLine]
layoutLines width widget = laidFor (layoutWidth width widget) widget

-- | The widget at the width, as tall as it is, but for a leaf, which is no taller than the height it is given, and a grid that scrolls, which is as tall as that. A grid whose rows can all be measured (`Hekhal.Terminal.Widget.heightsAt`) and that has the height it needs is laid out from its heights, which cost nothing; other grids by arranging each row.
arrange :: Int -> Int -> Widget -> Placed
arrange width height = \case
    Leaf widget ->
        let laid = layoutLines width widget
            natural = headingRows widget + sum [length l.displayRows | l <- laid]
         in Placed (Rectangle 0 0 width (min height natural)) (PlacedLeaf laid)
    Branch grid
        | grid.scrolls -> case heightsAt width grid of
            Just index -> Placed (Rectangle 0 0 width height) (indexedGrid width (const maxBound) index grid)
            Nothing ->
                let (placedRows, contentHeight, tops) = stackRows width (columnCount grid) (repeat maxBound) grid.spaced (map (.widgets) grid.rows)
                 in Placed (Rectangle 0 0 width height) (PlacedGrid contentHeight placedRows (rowAfter placedRows) (topOf tops))
        | Just index <- heightsAt width grid, height >= index.wholeHeight -> Placed (Rectangle 0 0 width index.wholeHeight) (indexedGrid width (index.rowHeights !) index grid)
        | otherwise ->
            let widgetRows = map (.widgets) grid.rows
                fills = [any isScrolling ws | ws <- widgetRows]
                cap = if or fills then max 3 (height `div` 3) else height
                natural = [if fill then Nothing else Just (rowHeight width (columnCount grid) cap ws) | (fill, ws) <- zip fills widgetRows]
                remaining = max 0 (height - sum [h | Just h <- natural])
                budgets = [maybe remaining id h | h <- natural]
                (placedRows, contentHeight, tops) = stackRows width (columnCount grid) budgets grid.spaced widgetRows
             in Placed (Rectangle 0 0 width contentHeight) (PlacedGrid contentHeight placedRows (rowAfter placedRows) (topOf tops))
  where
    isScrolling = \case
        Branch grid -> grid.scrolls
        Leaf _ -> False
    topOf tops i = fromMaybe 0 (listToMaybe (drop i tops))

indexedGrid :: Int -> (Int -> Int) -> Heights -> Grid -> Body
indexedGrid width budgetOf index grid = PlacedGrid index.wholeHeight (zipWith placeRow [0 ..] (map (.widgets) grid.rows)) (firstEndingBelow index) (index.rowTops !)
  where
    placeRow i ws = [p{rectangle = p.rectangle{top = index.rowTops ! i}} | p <- arrangeAcross width (columnCount grid) (budgetOf i) ws]

firstEndingBelow :: Heights -> Int -> Int
firstEndingBelow index y = search 0 (snd (bounds index.rowTops) + 1)
  where
    search low high
        | low >= high = low
        | index.rowTops ! middle + index.rowHeights ! middle > y = search low middle
        | otherwise = search (middle + 1) high
      where
        middle = (low + high) `div` 2

rowAfter :: [[Placed]] -> Int -> Int
rowAfter placedRows y = length (takeWhile (\ps -> bottom ps <= y) placedRows)
  where
    bottom ps = maybe 0 (.rectangle.top) (listToMaybe ps) + maximum (0 : map (.rectangle.height) ps)

rowHeight :: Int -> Int -> Int -> [Widget] -> Int
rowHeight width columns cap widgets = maximum (0 : [p.rectangle.height | p <- arrangeAcross width columns cap widgets])

arrangeAcross :: Int -> Int -> Int -> [Widget] -> [Placed]
arrangeAcross width columns budget widgets = zipWith place offsets (zip widths widgets)
  where
    widths = splitWidth width columns
    offsets = scanl (+) 0 widths
    place x (w, widget) = let Placed r b = arrange w budget widget in Placed r{left = x} b

stackRows :: Int -> Int -> [Int] -> Bool -> [[Widget]] -> ([[Placed]], Int, [Int])
stackRows width columns budgets spaced rows = (placedRows, total, tops)
  where
    arranged = [arrangeAcross width columns budget ws | (budget, ws) <- zip budgets rows]
    heights = [maximum (0 : [p.rectangle.height | p <- ps]) | ps <- arranged]
    gaps = zipWith (gapBetween spaced) (True : map collapsedRow rows) (map collapsedRow rows)
    ends = scanl (+) 0 (zipWith (+) gaps heights)
    tops = zipWith (+) ends gaps
    total = last ends + (if null rows then 0 else trailingGap spaced (collapsedRow (last rows)))
    placedRows = [[p{rectangle = p.rectangle{top = top}} | p <- ps] | (top, ps) <- zip tops arranged]

-- | How far a grid that scrolls is scrolled: from the start of the row with the identity, by that many lines more, and whether somebody scrolled it past its end, where it otherwise never is. A grid with no scroll is at the start.
data Scroll = Scroll {from :: Identity, within :: Int, pastEnd :: Bool}
    deriving (Eq, Show)

-- | How many lines a grid's content has down to its last line, without the blank one after it.
endOf :: Grid -> Int -> Int
endOf grid contentHeight = contentHeight - maybe 0 (trailingGap grid.spaced . collapsedRow . (.widgets) . snd) (unsnoc grid.rows)

lastPage :: Int -> Int -> Int
lastPage height contentHeight = max 0 (contentHeight - height)

-- | Whether a grid of the height, scrolled by that many lines of a content of the other height, shows what is below its end.
isPastEnd :: Int -> Int -> Int -> Bool
isPastEnd height contentHeight line = line > lastPage height contentHeight

-- | How many lines each scrolling grid of the placed widget is scrolled, by its path: the grids that scroll below ones that do not, which are all that count.
scrollLines :: Map Path Scroll -> Widget -> Placed -> Map Path Int
scrollLines scrolls = go []
  where
    go path widget placed = case (widget, placed.body) of
        (Branch grid, PlacedGrid contentHeight children _ top)
            | grid.scrolls -> Map.singleton path (maybe 0 (lineOf grid placed.rectangle.height contentHeight top) (Map.lookup path scrolls))
            | otherwise -> Map.unions [go (path <> [Coordinates r.key j]) w p | (r, ps) <- zip grid.rows children, (j, (w, p)) <- zip [0 ..] (zip r.widgets ps)]
        _ -> Map.empty
    lineOf grid height contentHeight top scroll =
        let furthest = if scroll.pastEnd then endOf grid contentHeight - 1 else lastPage height contentHeight
         in maybe 0 (\i -> max 0 (min furthest (top i + scroll.within))) (rowIndex scroll.from grid)

-- | The scroll that has the grid's first line at the line given of its content: none, at the start.
scrollTo :: Grid -> Placed -> Int -> Maybe Scroll
scrollTo grid placed line = case placed.body of
    PlacedGrid contentHeight _ rowAfterLine top
        | line > 0, Just r <- grid.rows !? rowAfterLine line -> Just (Scroll r.key (line - top (rowAfterLine line)) (isPastEnd placed.rectangle.height contentHeight line))
    _ -> Nothing

-- | How far the first grid that scrolls has scrolled, how tall it shows, and how tall its content is.
scrollOf :: Map Path Int -> Widget -> Placed -> Maybe (Int, Int, Int)
scrollOf scrolled = go []
  where
    go path widget placed = case (widget, placed.body) of
        (Branch grid, PlacedGrid contentHeight children _ _)
            | grid.scrolls -> Just (Map.findWithDefault 0 path scrolled, placed.rectangle.height, contentHeight)
            | otherwise -> foldr (\(r, ps) found -> foldr (\(j, (w, p)) f -> maybe f Just (go (path <> [Coordinates r.key j]) w p)) found (zip [0 ..] (zip r.widgets ps))) Nothing (zip grid.rows children)
        _ -> Nothing

-- | The placed widget at the path, in the content of the grid it is in.
placedAt :: Path -> Widget -> Placed -> Maybe Placed
placedAt [] _ placed = Just placed
placedAt (Coordinates identity c : rest) (Branch grid) placed = case placed.body of
    PlacedGrid _ children _ _
        | Just i <- rowIndex identity grid
        , Just r <- grid.rows !? i
        , Just child <- r.widgets !? c
        , Just placedChild <- (children !? i) >>= (!? c) ->
            placedAt rest child placedChild
    _ -> Nothing
placedAt _ _ _ = Nothing
