-- | The leaf widget: text, and what a cursor does to it: a selection, which rows it is drawn in never change, and edits.
module Hekhal.Text (
    TextWidget (..),
    TextState (..),
    Cursored (..),
    freshState,
    overlaid,
    reshapes,
    editing,
    cursorOf,
    stateAfter,
    Flow (..),
    Collapse (..),
    linesL,
    flowL,
    collapseL,
    Mode (..),
    Selection (..),
    textWidget,
    contents,
    dimmedNow,
    clear,
    shownLines,
    layoutWidth,
    laidFor,
    headingRows,
    naturalRows,
    toggleCollapse,
    move,
    leafLength,
    cursorX,
    enterRow,
    rowsOfLine,
    editedBy,
    collapseTo,
    moveCursor,
    Register (..),
    copySelection,
    copyLines,
    selected,
    selectionContents,
    firstPlace,
    lastPlace,
    insertionPlace,
) where

import Control.Applicative ((<|>))
import Data.List ((!?))
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import GHC.Records (HasField (..))
import Lens.Micro (Lens', set)

import Data.Sequence qualified as Seq
import Data.Text qualified as Text

import Hekhal.Cell (Cell (..), characterWidth, locate, rowWidth, textWidth)
import Hekhal.Internal.Edit (Edit, Register (..), linesTouched)
import Hekhal.Internal.Keymap (Mode (..))
import Hekhal.Internal.Motion
import Hekhal.Internal.Render
import Hekhal.Internal.Select

-- | A widget of text: the lines, how they flow, and how it is set in its place. What the cursor does in it is the window's (`TextState`).
data TextWidget = TextWidget
    { marker :: Maybe Char
    -- ^ In the gutter beside the first row; `├` goes on down the gutter of the other rows as `│`, which joins it to the widget below.
    , heading :: Maybe Text
    -- ^ A row of its own above the text, which isn't part of it.
    , headingDimmed :: Bool
    -- ^ Whether the heading is dim, as a note is, instead of bold, as a title is.
    , stamp :: Text
    -- ^ At the right edge of the first row.
    , dimmed :: Bool
    , dimmedWhenCollapsed :: Bool
    -- ^ Whether the text is dim while it is collapsed, as the window has it, and not when it is open.
    , slanted :: Bool
    , leadBold :: Int
    -- ^ How many characters at the start of the first line are bold.
    , key :: Maybe Text
    -- ^ What the app calls the text by, to find it again.
    , gutter :: Int
    -- ^ The columns at the left that hold the marker.
    , margin :: Int
    -- ^ The columns at the right that the text leaves free, the first of which is where the cursor stands past a row's end.
    , look :: Rendered
    -- ^ What it looks like; changed only by its lenses, so that the layouts made are of what is there.
    , editable :: Bool
    , spread :: Bool
    -- ^ Whether the row that starts with this text is set apart by blank lines though the text is collapsed: a statement's command, when any part of the statement is open.
    }

-- | What a window keeps of a text it has a cursor in or has visited, by the text's path: the selection, the column that vertical motions keep to, the row it is scrolled to, whether the cursor has been there, and what the cursor changed in the text itself: the lines typed, and whether it is collapsed.
data TextState = TextState
    { selection :: Selection
    , wanted :: Maybe Int
    -- ^ The column of the screen that j and k keep to, as vim's 'curswant' is, until a command moves along the row. It is where the character starts: a right end is a column past it.
    , topRow :: Int
    , visited :: Bool
    , edited :: Maybe Text
    -- ^ The lines as typed, when they are not the widget's.
    , collapsing :: Maybe Collapse
    -- ^ Whether the text is collapsed, when that is not as the widget has it.
    }

-- | A text as the cursor sees it, with what it changed in it applied: what the motions and edits work on.
data Cursored = Cursored {widget :: TextWidget, state :: TextState}

-- | A widget of the text, flowing as given, which can be edited or not.
textWidget :: Flow -> Bool -> Text -> TextWidget
textWidget flow editable text =
    TextWidget
        { marker = Nothing
        , heading = Nothing
        , headingDimmed = False
        , stamp = ""
        , dimmed = False
        , dimmedWhenCollapsed = False
        , slanted = False
        , leadBold = 0
        , key = Nothing
        , gutter = 2
        , margin = 2
        , look = rendered (Content (Seq.fromList (Text.splitOn "\n" text)) flow Whole)
        , editable
        , spread = False
        }

-- | What a window has of a text nobody has been in: the first character selected.
freshState :: TextWidget -> TextState
freshState widget = TextState (Selection 0 (min 1 (leafLength widget))) Nothing 0 False Nothing Nothing

-- | The widget with what the cursor changed in it applied.
overlaid :: TextState -> TextWidget -> TextWidget
overlaid state = maybe id (set collapseL) state.collapsing . maybe id (\typed -> set linesL (Seq.fromList (Text.splitOn "\n" typed))) state.edited

-- | Whether what the cursor changed in a text changes how it is laid out.
reshapes :: TextState -> Bool
reshapes state = isJust state.edited || isJust state.collapsing

-- | The text as the window's state, if it has any, has it: changes applied, and the selection kept within what the text holds now.
editing :: TextWidget -> Maybe TextState -> Cursored
editing base saved = Cursored widget (cursorOf widget saved)
  where
    widget = overlaid (fromMaybe (freshState base) saved) base

-- | What the window has of a text that has its changes applied already, with the selection kept within what it holds now.
cursorOf :: TextWidget -> Maybe TextState -> TextState
cursorOf widget saved = state{selection = Selection (min size state.selection.start) (min size state.selection.end)}
  where
    state = fromMaybe (freshState widget) saved
    size = leafLength widget

-- | What the window keeps of a text after the cursor did something to it, which is nothing about its lines or collapsing where they are the base widget's.
stateAfter :: TextWidget -> Cursored -> TextState
stateAfter base done =
    done.state
        { edited = if done.widget.lines == base.lines then Nothing else Just (Text.intercalate "\n" (foldr (:) [] done.widget.lines))
        , collapsing = if done.widget.collapse == base.collapse then Nothing else Just done.widget.collapse
        }

-- | Whether the widget is drawn dim now.
dimmedNow :: TextWidget -> Bool
dimmedNow widget = widget.dimmed || (widget.dimmedWhenCollapsed && widget.collapse == Collapsed)

-- | The text of the widget, its lines joined.
contents :: TextWidget -> Text
contents widget = Text.intercalate "\n" (foldr (:) [] (if widget.flow == Ansi then shownLines widget else widget.lines))

instance HasField "lines" TextWidget Lines where
    getField widget = (content widget.look).lines

instance HasField "flow" TextWidget Flow where
    getField widget = (content widget.look).flow

instance HasField "collapse" TextWidget Collapse where
    getField widget = (content widget.look).collapse

-- | The lines of the widget.
linesL :: Lens' TextWidget Lines
linesL = through linesLens

-- | How the widget's lines flow.
flowL :: Lens' TextWidget Flow
flowL = through flowLens

-- | Whether the widget's lines are collapsed.
collapseL :: Lens' TextWidget Collapse
collapseL = through collapseLens

through :: Lens' Content a -> Lens' TextWidget a
through part f widget = (\rendered' -> widget{look = rendered'}) <$> (contentLens . part) f widget.look

-- | The text with nothing in it.
clear :: Cursored -> Cursored
clear = rewritten "" (Selection 0 0)

-- | The lines the widget shows: all, or if it is collapsed, the first.
shownLines :: TextWidget -> Lines
shownLines widget = displayed widget.look

-- | The text collapsed if it is expanded, and expanded if it is collapsed.
toggleCollapse :: Cursored -> Cursored
toggleCollapse e = case e.widget.collapse of
    Whole -> e
    Collapsed -> e{widget = set collapseL Expanded e.widget}
    Expanded -> e{widget = set collapseL Collapsed e.widget, state = e.state{selection = Selection 0 0}}

-- | The width the text of a leaf as wide as given is laid out to: what is left of it past the gutter and the margin.
layoutWidth :: Int -> TextWidget -> Int
layoutWidth width widget = max 1 (width - widget.gutter - widget.margin)

floatOf :: TextWidget -> Int
floatOf widget = if widget.heading == Nothing && not (Text.null widget.stamp) then textWidth widget.stamp + 1 else 0

-- | The lines of a text laid out for a width as wide as 'layoutWidth' gives.
laidFor :: Int -> TextWidget -> [LaidLine]
laidFor width widget = laidAt widget.look width (floatOf widget)

-- | The rows that the widget's heading takes.
headingRows :: TextWidget -> Int
headingRows widget = if isJust widget.heading then 1 else 0

-- | The rows a widget as wide as given takes when nothing limits its height: its heading and every row of its lines.
naturalRows :: Int -> TextWidget -> Int
naturalRows width widget = headingRows widget + rowsAt widget.look (layoutWidth width widget) (floatOf widget)

-- | The first and last places the selection covers; a selection of nothing covers the place it is at.
selected :: Lines -> Selection -> (Pos, Pos)
selected ls selection = (fromIndex ls selection.start, fromIndex ls (max selection.start (selection.end - 1)))

-- | The text that the selection spans.
selectionContents :: Cursored -> Text
selectionContents e = selectionText (flatten (shownLines e.widget)) e.state.selection

-- | The place of the selection's first character, which backward motions and `k` go from.
firstPlace :: Cursored -> Pos
firstPlace e = fst (selected (shownLines e.widget) e.state.selection)

-- | The place of the selection's last character, which `j` goes from.
lastPlace :: Cursored -> Pos
lastPlace e = snd (selected (shownLines e.widget) e.state.selection)

-- | The place typing goes to, which is the selection's end.
insertionPlace :: Cursored -> Pos
insertionPlace e = fromIndex (shownLines e.widget) e.state.selection.end

-- | The text with its selection moved by a motion, which moves an end of the selection, the right one if it goes forward and the left one if it goes back, or the other one if Alt asks. Selecting, only that end moves, and if it passes the other they swap roles; else the selection is the object the end went by, the one it came to. Also whether the selection changed at all: a motion that didn't is at an edge of the text. Vertical motions go by the rows the text is drawn in, which are `layoutWidth` wide, to the gap at the same column of the screen.
move :: Int -> Bool -> Bool -> Motion -> Maybe Int -> Cursored -> (Cursored, Bool)
move width extending opposite motion count e = (e{state = e.state{selection = final, wanted = wanted', visited = True}}, isJust moved)
  where
    shown = shownLines e.widget
    text = flatten shown
    n = fromMaybe 1 count
    original = e.state.selection
    edge = edgeOfMove motion opposite
    (moved, wanted') = case motion of
        DownLine -> byRows n
        UpLine -> byRows (-n)
        LineEnd -> (endMove edge motion n text original, Just (maxBound `div` 2))
        _ -> (endMove edge motion n text original, Nothing)
    final = case moved of
        Nothing
            | not extending && stopsAtTheEnd -> Selection (endGap edge original) (endGap edge original)
            | otherwise -> original
        Just m
            | extending -> extendedTo edge m.landing original
            | m.object == original && not (isEmpty original) -> Selection m.landing m.landing
            | otherwise -> m.object
    stopsAtTheEnd = case motion of
        Seek _ _ -> True
        NextWordStart -> opposite
        PrevWordStart -> opposite
        NextWordEnd -> opposite
        PrevWordEnd -> opposite
        _ -> False
    isEmpty s = s.start == s.end
    byRows delta = case moveRows width delta (fromIndex shown (endGap edge original)) (fmap (+ gapOffset) e.state.wanted) e.widget of
        Just (p, x) ->
            let target = toIndex shown p
                (startLine, endLine) = lineBounds text target
                object = case edge of
                    RightEdge -> Selection (max startLine (target - 1)) target
                    LeftEdge | target >= endLine && target > startLine -> Selection (target - 1) target
                    LeftEdge -> Selection target (min endLine (target + 1))
             in (Just (EndMove target object), Just (x - gapOffset))
        Nothing -> (Nothing, e.state.wanted)
    gapOffset = if edge == RightEdge then 1 else 0

-- | How many characters the text shows, line breaks included.
leafLength :: TextWidget -> Int
leafLength widget = Text.length (flatten (shownLines widget))

moveRows :: Int -> Int -> Pos -> Maybe Int -> TextWidget -> Maybe (Pos, Int)
moveRows width delta from wanted widget = case walk (from.row, rowIndex) (abs delta) of
    (_, 0) -> Nothing
    ((r, i), _) -> Just (Pos r (columnAt (lineLength shown r) (i == length (rowsOf r) - 1) (fromMaybe [] (rowsOf r !? i)) wantedX), wantedX)
  where
    shown = shownLines widget
    rowsOf r = if isJust (laidFor width widget !? r >>= (.picture)) then [[]] else rowsOfLine width widget r
    (rowIndex, x) = locate (rowsOf from.row) from.col
    wantedX = fromMaybe x wanted
    walk place steps = go place 0
      where
        go here taken
            | taken >= steps = (here, taken)
            | otherwise = maybe (here, taken) (\next -> go next (taken + 1)) (step here)
    step (r, i)
        | delta > 0 = if i + 1 < length (rowsOf r) then Just (r, i + 1) else if r < lastRow shown then Just (r + 1, 0) else Nothing
        | i > 0 = Just (r, i - 1)
        | r > 0 = Just (r - 1, length (rowsOf (r - 1)) - 1)
        | otherwise = Nothing

-- | The column of the screen a place is at, or the one wanted, when the text is laid out to that width.
cursorX :: Int -> Pos -> Cursored -> Int
cursorX width from e = fromMaybe (snd (locate (rowsOfLine width e.widget from.row) from.col)) e.state.wanted

-- | The rows of the line when laid out in the width.
rowsOfLine :: Int -> TextWidget -> Int -> [[Cell]]
rowsOfLine width widget r = maybe [[]] (.displayRows) (laidFor width widget !? r)

-- | The text with its selection on the character in its first row, or its last, at a column of the screen.
enterRow :: Int -> Bool -> Int -> Cursored -> Cursored
enterRow width fromAbove x e = e{state = e.state{selection = characterAt (flatten shown) (toIndex shown p{col = max 0 (min p.col (lineLength shown r - 1))}), wanted = Just x, visited = True}}
  where
    shown = shownLines e.widget
    r = if fromAbove then 0 else lastRow shown
    rows = rowsOfLine width e.widget r
    p = Pos r (columnAt (lineLength shown r) (not fromAbove || length rows == 1) (fromMaybe [] (listToMaybe (if fromAbove then rows else reverse rows))) x)

columnAt :: Int -> Bool -> [Cell] -> Int -> Int
columnAt lineLen isLastRow cells wantedX
    | isLastRow && wantedX >= rowWidth cells = lineLen
    | otherwise = fromMaybe 0 (listToMaybe (reverse before) <|> listToMaybe (mapMaybe (.column) cells))
  where
    before = [k | (start, Cell{column = Just k}) <- zip offsets cells, start <= wantedX]
    offsets = scanl (+) 0 [characterWidth c.character | c <- cells]

-- | The text edited, if it is editable.
editedBy :: Edit -> Cursored -> Cursored
editedBy edit e
    | e.widget.editable = uncurry rewritten (edit (contents e.widget, e.state.selection)) e
    | otherwise = e

rewritten :: Text -> Selection -> Cursored -> Cursored
rewritten text selection e = Cursored (set linesL (Seq.fromList (Text.splitOn "\n" text)) e.widget) e.state{selection, wanted = Nothing, visited = True}

-- | The text with its selection of the one character at an edge of it.
collapseTo :: Edge -> Cursored -> Cursored
collapseTo edge e = e{state = e.state{selection = collapsedTo edge e.state.selection}}

-- | Moves the place typing goes to, as the arrow keys, Home and End do: by a character, a row of the text as drawn in the width, or to an end of the line. Anything else leaves it be.
moveCursor :: Int -> Motion -> Cursored -> Cursored
moveCursor width motion e = case motion of
    LeftChar -> at (max 0 (end - 1)) Nothing
    RightChar -> at (min (leafLength e.widget) (end + 1)) Nothing
    LineStart -> at (fst (lineBounds text end)) Nothing
    LineEnd -> at (snd (lineBounds text end)) Nothing
    DownLine -> byRows 1
    UpLine -> byRows (-1)
    _ -> e
  where
    shown = shownLines e.widget
    text = flatten shown
    end = e.state.selection.end
    at i wanted = e{state = e.state{selection = Selection i i, wanted, visited = True}}
    byRows delta = maybe e (\(place, x) -> at (toIndex shown place) (Just x)) (moveRows width delta (fromIndex shown end) e.state.wanted e.widget)

-- | What a selection holds: the text it covers as shown, but all of a Markdown text, if it covers it all, as written.
copySelection :: Cursored -> Register
copySelection e = Register (if whole && e.widget.flow == Markdown then contents e.widget else selectionContents e) False
  where
    whole = e.state.selection.start == 0 && e.state.selection.end >= leafLength e.widget

-- | The lines the selection touches, each with its line break.
copyLines :: Cursored -> Register
copyLines e = Register (Text.take (end - s) (Text.drop s text)) True
  where
    text = contents e.widget
    (s, end) = linesTouched text e.state.selection
