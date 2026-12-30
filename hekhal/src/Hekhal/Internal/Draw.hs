-- | Rows of styled text for a widget tree: what each widget shows, and where each has been drawn.
module Hekhal.Internal.Draw (
    Look (..),
    Shade (..),
    Highlight (..),
    shadeOf,
    shade,
    highlightOf,
    drawWidget,
    areasOf,
    areaAt,
    blank,
) where

import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.List (inits, isPrefixOf, (!?))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text

import Hekhal.Cell
import Hekhal.Internal.Arrange
import Hekhal.Internal.Highlight (Syntax (..))
import Hekhal.Internal.Markdown (Emphasis (..))
import Hekhal.Internal.Motion (Pos (..), lineLength)
import Hekhal.Terminal.Widget
import Hekhal.Text (Selection (..), TextState (..), TextWidget (..), cursorOf, dimmedNow, selected, shownLines)
import Hekhal.View
import Replumb.Entry (Kind (..))

-- | A row of spaces.
blank :: Int -> [Span]
blank width = [Span plainStyle (Text.replicate width " ")]

-- | How the window looks at the cursor: where it is, whether it is in this window, whether it is inserting, which the terminal's own cursor shows, whether its selections show at all, the texts a selection goes over that the cursor isn't in, whose selections look as that of the one it is in, the texts of widgets selected as a whole, which are all in reverse, and what the window keeps of the texts, of the grids' remembered widgets and of how far the grids that scroll are scrolled.
data Look = Look {at :: Focus, live :: Bool, insertingNow :: Bool, selections :: Bool, spanning :: [Path], reversedWhole :: [Path], textStates :: Map Path TextState, rememberedSteps :: Map Path Coordinates, scrolledLines :: Map Path Int}

-- | How something selected is drawn: in reverse where the keys go, shaded where they do not, as it is when it is not selected. Anything that draws a selection, of a text, a whole widget, its gutter or a terminal's rows, asks `shadeOf`.
data Shade = Unshaded | Shaded | Reversed deriving (Eq, Ord, Show)

-- | How a selection looks given whether the surface it is on is focused and whether the thing is selected.
shadeOf :: Bool -> Bool -> Shade
shadeOf focused isSelected
    | not isSelected = Unshaded
    | focused = Reversed
    | otherwise = Shaded

-- | A span drawn in the shade.
shade :: Shade -> Span -> Span
shade = \case
    Unshaded -> id
    Shaded -> \s -> s{style = s.style{shaded = True}}
    Reversed -> reversedSpan

-- | How a widget's body and its gutter are drawn.
data Highlight = Highlight {body :: Shade, gutter :: Shade}

-- | How the widget at the path is drawn, being selected as a whole or in a grid that is (a text selected only in part is not drawn through this), or being, or being in, a widget that a grid remembers the cursor was in when the cursor has left it, which is shaded whether the window is focused or not. The gutter of a widget that is the only one selected is not part of the selection, so that its mark shows.
highlightOf :: Look -> Path -> Highlight
highlightOf look path = Highlight body (if alone then Unshaded else body)
  where
    body = max (shadeOf look.live isSelected) (if look.selections && leftBehind then Shaded else Unshaded)
    isSelected = look.selections && any (\prefix -> look.at == OnWidget prefix || prefix `elem` look.reversedWhole) (inits path)
    alone = look.at == OnWidget path && look.reversedWhole `elem` [[], [path]]
    leftBehind = or [remembered parent step && not (onFocusPath (parent <> [step])) | (parent, step) <- zip (inits path) path]
    remembered parent step = Map.lookup parent look.rememberedSteps == Just step
    onFocusPath prefix = look.live && prefix `isPrefixOf` focusPath look.at

-- | A widget of a tree drawn in the rows its arrangement gives it, given the tree it is in and its path. A leaf draws its selection if the focus is in its text, and is all in reverse if the focus is on it, or on a grid it is in, but for its gutter if it has a mark in it and is the only widget selected. The widget a grid remembers the cursor was in, when it isn't there now, is shaded as a selection a cursor has left is. A grid that scrolls draws only the rows it shows, and a `~` for each below its end, once it is scrolled past that.
drawWidget :: Look -> Path -> Widget -> Placed -> [[Span]]
drawWidget look path widget placed = case (widget, placed.body) of
    (Leaf text, PlacedLeaf laid) ->
        let state = cursorOf text (Map.lookup path look.textStates)
            barHere = look.insertingNow || state.selection.start == state.selection.end
            typing = look.live && look.at == InText path && barHere
            isSelected = look.at == InText path || path `elem` look.spanning
            selection
                | not look.selections || typing = Unshaded
                | otherwise = max (shadeOf look.live isSelected) (if state.visited || look.at == InText path then Shaded else Unshaded)
         in drawLeaf selection (look.selections && look.live && isSelected) highlight state text placed.rectangle laid
    (Branch grid, PlacedGrid contentHeight children rowAt _) ->
        let filler width = map (shade highlight.body) (blank width)
            rowBlock r ps =
                foldr zipRows (replicate height []) (zipWith (\j (w, p) -> padRows (filler p.rectangle.width) height (drawWidget look (path <> [Coordinates r.key j]) w p)) [0 ..] (zip r.widgets ps))
              where
                height = maximum (0 : [p.rectangle.height | p <- ps])
            blocksFrom k = [(first.rectangle.top, maximum (map (.rectangle.height) ps), spanned r, rowBlock r ps) | (r, ps@(first : _)) <- zip (drop k grid.rows) (drop k children)]
            blankRow = filler placed.rectangle.width
            spanned r = any (\leaf -> any (\j -> (path <> [Coordinates r.key j]) `isPrefixOf` leaf) [0 .. length r.widgets - 1]) (look.spanning <> look.reversedWhole)
            from y = from' False y (blocksFrom (max 0 (rowAt y - 1)))
            from' before y = \case
                [] -> []
                (top, rowHeight, over, block) : rest
                    | top + rowHeight <= y -> from' over y rest
                    | otherwise -> replicate (max 0 (top - y)) (if before && over then map (shade (shadeOf look.live True)) blankRow else blankRow) <> drop (max 0 (y - top)) block <> from' over (top + rowHeight) rest
            (shownRows, belowEnd)
                | isPastEnd placed.rectangle.height contentHeight scrollOffset = (take (endOf grid contentHeight - scrollOffset) (from scrollOffset), Span plainStyle{dim = True} "~" : blank (placed.rectangle.width - 1))
                | otherwise = (from scrollOffset, blankRow)
         in if grid.scrolls
                then padRows belowEnd placed.rectangle.height shownRows
                else padRows blankRow contentHeight (from 0)
    _ -> []
  where
    highlight = highlightOf look path
    scrollOffset = Map.findWithDefault 0 path look.scrolledLines
    zipRows = zipWith (<>)

reversedSpan :: Span -> Span
reversedSpan s = s{style = s.style{reversed = True, shaded = False}}

padRows :: [Span] -> Int -> [[Span]] -> [[Span]]
padRows filler height rows = take height (rows <> repeat filler)

drawLeaf :: Shade -> Bool -> Highlight -> TextState -> TextWidget -> Rectangle -> [LaidLine] -> [[Span]]
drawLeaf selection pictured highlight state widget rectangle laid = take rectangle.height (drop state.topRow (zipWith frame [0 :: Int ..] (map (False,) heading <> body)))
  where
    width = rectangle.width
    gutterWidth = widget.gutter
    stampWidth = textWidth widget.stamp
    baseStyle = plainStyle{dim = dimmedNow widget, italic = widget.slanted}
    frame index (barred, row) =
        let marks = [gutter index barred | gutterWidth > 0]
            rest = pad (width - gutterWidth - (if index == 0 then stampWidth else 0)) row <> [Span plainStyle{dim = True} widget.stamp | index == 0, not (Text.null widget.stamp)]
         in if isJust widget.marker then map (shade highlight.gutter) marks <> finished rest else finished (marks <> rest)
    finished = map (shade highlight.body)
    gutter index barred
        | barred = Span plainStyle{dim = dimmedNow widget} (Text.take gutterWidth "│ ")
        | index == 0, Just m <- widget.marker = Span plainStyle{dim = dimmedNow widget} (Text.take gutterWidth (Text.pack [m, ' ']))
        | Just m <- widget.marker, m `elem` ("├┌│" :: String) = Span plainStyle{dim = dimmedNow widget} (Text.take gutterWidth "│ ")
        | otherwise = Span plainStyle{dim = dimmedNow widget} (Text.replicate gutterWidth " ")
    heading = [[Span (if widget.headingDimmed || dimmedNow widget then plainStyle{dim = True, bold = not widget.headingDimmed} else plainStyle{bold = True}) (clip (width - gutterWidth - stampWidth - 1) h)] | Just h <- [widget.heading]]
    body = concat [if isJust line.picture then map ((pictureSelected r,) . const blankSpans) line.displayRows else map ((False,) . spans) (marked r line.displayRows (if r == 0 then (\k -> if k < widget.leadBold then Strong else line.emphasisAt k) else line.emphasisAt)) | (r, line) <- zip [0 ..] laid]
    blankSpans = [Span plainStyle (Text.replicate (max 0 (width - gutterWidth - stampWidth)) " ")]
    pictureSelected r = pictured && isJust (range r)
    marked r rows emphasis = [[(c.character, cellStyle emphasis r c before after) | (c, before, after) <- zip3 row (init (befores row)) (drop 1 (afters row))] <> [(' ', blankStyle r rows) | i `elem` pseudoRows r rows, isJust selectionIn] | (i, row) <- zip [0 :: Int ..] rows]
    blankStyle _ _ = fromMaybe plainStyle selectionIn
    pseudoRows r rows = [fst (locate rows k) | isJust selectionIn, Just (lo, hi) <- [range r], k <- [lo .. min hi (lineLength widget.lines r)], not (shown rows k)]
    shown rows k = any (any ((== Just k) . (.column))) rows
    (from, to) = selected (shownLines widget) state.selection
    range r
        | r < from.row || r > to.row = Nothing
        | otherwise = Just (if r == from.row then from.col else 0, if r == to.row then to.col else maxBound)
    selectionIn = case selection of
        Unshaded -> Nothing
        Shaded -> Just plainStyle{shaded = True}
        Reversed -> Just plainStyle{reversed = True}
    selecting selectionStyle own = if selectionStyle.reversed then selectionStyle{dim = False} else own{shaded = True}
    befores row = scanl (\before c -> c.column <|> before) Nothing row
    afters row = scanr (\c after -> c.column <|> after) Nothing row
    inSelection r k = maybe False (\(lo, hi) -> k >= lo && k <= hi) (range r)
    cellStyle emphasis r c before after = case (selectionIn, c.column) of
        (Just selectionStyle, Just k) | inSelection r k -> selecting selectionStyle (emphasised (emphasis k))
        (Just selectionStyle, Nothing) | Just b <- before, Just a <- after, inSelection r b, inSelection r a -> selecting selectionStyle baseStyle
        (_, Just k) -> emphasised (emphasis k)
        _ -> baseStyle
    emphasised = \case
        Plain -> baseStyle
        Strong -> baseStyle{bold = True}
        Emphasised -> baseStyle{italic = True}
        Code -> baseStyle{code = True}
        StrongEmphasised -> baseStyle{bold = True, italic = True}
        Highlighted syntax -> highlightedStyle syntax
        Painted style -> style{dim = style.dim || baseStyle.dim, italic = style.italic || baseStyle.italic}
        Coloured kind -> colouredStyle kind
    -- ls --color's defaults; LS_COLORS isn't read
    colouredStyle = \case
        Directory -> baseStyle{bold = True, foreground = Just (Indexed 4)}
        Symlink -> baseStyle{bold = True, foreground = Just (Indexed 6)}
        Orphan -> baseStyle{bold = True, foreground = Just (Indexed 1)}
        Executable -> baseStyle{bold = True, foreground = Just (Indexed 2)}
        Socket -> baseStyle{bold = True, foreground = Just (Indexed 5)}
        Pipe -> baseStyle{foreground = Just (Indexed 3)}
        Device -> baseStyle{bold = True, foreground = Just (Indexed 3)}
        Regular -> baseStyle
    -- the colours of the operator's editor
    highlightedStyle = \case
        Keyword -> baseStyle{bold = True}
        StringLiteral -> baseStyle{foreground = Just (Indexed 2)}
        NumberLiteral -> baseStyle{foreground = Just (Indexed 5)}
        Comment -> baseStyle{foreground = Just (Indexed 3)}
        Operator -> baseStyle{dim = True}
    spans = map (\group@((_, style) :| _) -> Span style (Text.pack (map fst (toList group)))) . NonEmpty.groupBy (\a b -> snd a == snd b)
    pad room row = row <> blank (max 0 (room - sum [textWidth s.text | s <- row]))

clip :: Int -> Text -> Text
clip width = Text.pack . go 0 . Text.unpack
  where
    go used = \case
        c : cs | used + characterWidth c <= width -> c : go (used + characterWidth c) cs
        _ -> []

-- | Each widget of the tree with where it is on the screen, given how far its grids that scroll are scrolled and where its parent's content starts. A grid that scrolls has the widgets of the rows that are at all in view only.
areasOf :: Map Path Int -> (Int, Int) -> Path -> Widget -> Placed -> [(Path, Widget, Rectangle)]
areasOf scrolled origin path widget placed = (path, widget, areaIn origin placed) : below
  where
    here = areaIn origin placed
    scrollOffset = scrolledBy scrolled path widget
    below = case (widget, placed.body) of
        (Branch grid, PlacedGrid _ children rowAt _) ->
            let first = if grid.scrolls then rowAt scrollOffset else 0
                inView (_, ps) = not grid.scrolls || maybe True (\p -> p.rectangle.top < scrollOffset + placed.rectangle.height) (listToMaybe ps)
             in concat [areasOf scrolled (here.left, here.top - scrollOffset) (path <> [Coordinates r.key j]) w p | (r, ps) <- takeWhile inView (zip (drop first grid.rows) (drop first children)), (j, (w, p)) <- zip [0 ..] (zip r.widgets ps)]
        _ -> []

areaIn :: (Int, Int) -> Placed -> Rectangle
areaIn (originColumn, originRow) placed = placed.rectangle{left = originColumn + placed.rectangle.left, top = originRow + placed.rectangle.top}

scrolledBy :: Map Path Int -> Path -> Widget -> Int
scrolledBy scrolled path = \case
    Branch grid | grid.scrolls -> Map.findWithDefault 0 path scrolled
    _ -> 0

-- | Where the widget at the path is on the screen, whether it is in view or not.
areaAt :: Map Path Int -> Path -> Widget -> Placed -> Maybe Rectangle
areaAt scrolled = go (0, 0) []
  where
    go origin walked path widget placed = case (path, widget, placed.body) of
        ([], _, _) -> Just (areaIn origin placed)
        (step@(Coordinates identity c) : rest, Branch grid, PlacedGrid _ children _ _)
            | Just i <- rowIndex identity grid
            , Just r <- grid.rows !? i
            , Just child <- r.widgets !? c
            , Just placedChild <- (children !? i) >>= (!? c) ->
                let here = areaIn origin placed in go (here.left, here.top - scrolledBy scrolled walked widget) (walked <> [step]) rest child placedChild
        _ -> Nothing
