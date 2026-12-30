-- | A statement, with what it showed, as a widget in a window's rows: the one way hekhal shows one, in the shell's history and in any page that lists statements run elsewhere, so that they look alike. The command as Haskell, with at its right who ran it if it was not the shell, how long it took and when, and under it each output as a widget of its own, hung from a line at the left as a tool call's results are. A statement is open, and shows all of its outputs, or collapsed, and shows a summary of each in a row (`summary`). Enter opens or collapses what is selected: the statement's widget, all of its outputs at once; an output, that one alone; the command, only the command.
module Hekhal.Statement (
    Statement (..),
    Output (..),
    Part (..),
    toggled,
    opened,
    expanded,
    outputsOf,
    summary,
    directoryAt,
    widget,
    restamped,
    toggling,
    gutterWidth,
    collapsed,
    previewLines,
    moreLines,
    clock,
    listing,
) where

import Data.Char (isSpace)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (transpose, unfoldr)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time qualified as Time
import Lens.Micro (set)
import System.FilePath ((</>))

import Dub.Key (Key (..), Modifier)
import Hekhal.Cell (textWidth)
import Hekhal.Terminal.Widget
import Hekhal.Text (Collapse (..), Flow (..), TextWidget (..), collapseL, textWidget)
import Hekhal.Window (Window (..))
import Replumb.Diff (FileDiff (..), Hunk (..))
import Replumb.Diff qualified as Diff
import Replumb.Display (Display)
import Replumb.Display qualified as Display
import Replumb.Entry (Entry (..))
import Replumb.Entry qualified as Entry

-- | What a statement showed: text, Haskell, which is highlighted, text written as Markdown, which is set flush to both edges as a page shows it, given with the stamp to show at the right of its first row, rows of the window that something else is painted over, as a program's terminal is, given as the text of each row, which is what copying the widget gives, paths in a grid of widgets, one each, coloured by their kinds, in the directory that relative ones are relative to, the rows of a table, with how each column is set: flush for prose, highlighted for Haskell, else wrapped, or changes to files, their lines coloured. An output can have a heading, bold above it as a title is, and can be one that is open until the statement is collapsed, whatever the others are.
data Output = Shown Text | Coded Text | Written Text Text | Blank [Text] | Listing FilePath [Entry] | Tabulated [Flow] [[Text]] | Diffed [FileDiff] | Headed Text Output | Opened Output

-- | What a display is shown as, each part of it its own output: text as text, Haskell as highlighted code, prose as Markdown, a grid of paths and a table as what they are. What has nothing in it, or only blank space, shows nothing.
outputsOf :: Display -> [Output]
outputsOf = \case
    Display.Plain text -> [Shown text | not (Text.all isSpace text)]
    Display.Prose text -> [Written "" text | not (Text.all isSpace text)]
    Display.Haskell text -> [Coded text | not (Text.all isSpace text)]
    Display.Grid directory entries -> [Listing directory entries | not (null entries)]
    Display.Table rows -> [Tabulated (map columnFlow (transpose rows)) (map (map cellText) rows) | not (null rows)]
    Display.Diff changes -> [Diffed changes | not (null changes)]
    Display.Stack displays -> concatMap outputsOf displays
    picture@Display.Picture{} -> [Shown (Display.plain picture)]
  where
    columnFlow cells
        | any isProse cells = Justified
        | any isCode cells && all (\cell -> isCode cell || Text.all isSpace (Display.plain cell)) cells = Haskell
        | otherwise = Wrapped
    isProse = \case Display.Prose _ -> True; _ -> False
    isCode = \case Display.Haskell _ -> True; _ -> False
    cellText = Text.replace "\t" " " . Text.replace "\n" " " . Display.plain

-- | What a collapsed output shows in its place, one row of the same kind where it can be: text of one line is itself, longer text how many lines it has, Markdown its first line, paths and a table how many there are, changes to files how many files and lines; a heading stays. A terminal's rows are cut by whoever paints them, so they are as they are.
summary :: Output -> Output
summary = \case
    Shown text -> Shown (lineOrCount text)
    Coded text -> case textLines text of
        [line] -> Coded line
        lines' -> Shown (counted (length lines') "line")
    Written stamp text -> Written stamp (fromMaybe "" (listToMaybe (filter (not . Text.all isSpace) (textLines text))))
    Blank rows -> Blank rows
    Listing _ entries -> Shown (counted (length entries) "path")
    Tabulated _ rows -> Shown (counted (length rows) "row")
    Diffed changes -> Shown ("Edited " <> counted (length changes) "file" <> ", +" <> Text.pack (show (changed isAdded changes)) <> "/-" <> Text.pack (show (changed isRemoved changes)) <> " lines")
    Headed heading what -> Headed heading (summary what)
    Opened what -> summary what
  where
    lineOrCount text = case textLines text of
        [line] -> line
        lines' -> counted (length lines') "line"
    counted :: Int -> Text -> Text
    counted n noun = Text.pack (show n) <> " " <> noun <> (if n == 1 then "" else "s")
    changed which changes = length [line | change <- changes, hunk <- change.hunks, line <- hunk.lines, which line]
    isAdded = \case Diff.Added _ -> True; _ -> False
    isRemoved = \case Diff.Removed _ -> True; _ -> False

textLines :: Text -> [Text]
textLines = Text.splitOn "\n" . Text.dropWhileEnd (== '\n')

colouredDiff :: [FileDiff] -> Text
colouredDiff = Text.intercalate "\n" . concatMap coloured
  where
    coloured change = [escape "1" (Text.pack path) | Just path <- [change.path]] <> concatMap (hunkLines . Text.lines . Text.pack . show) change.hunks
    hunkLines = \case
        header : changed -> escape "36" header : map line changed
        [] -> []
    line text = case Text.take 1 text of
        "+" -> escape "32" text
        "-" -> escape "31" text
        _ -> text
    escape code text = "\ESC[" <> code <> "m" <> text <> "\ESC[0m"

-- | The directory that Enter makes the working one: the path that the widget the cursor is on, or the text it is in, lists, if it lists a directory or a link to one.
directoryAt :: Widget -> Window -> Maybe FilePath
directoryAt root window = case widgetAt (focusPath window.focus) root of
    Just (Leaf leaf) -> Text.unpack <$> leaf.key
    _ -> Nothing

-- | How a running program's terminal is cut while it is collapsed, as it is being watched: how many of its lines are hidden, and the last `previewLines`, which it shows.
collapsed :: [a] -> (Int, [a])
collapsed items = (hidden, drop hidden items)
  where
    hidden = max 0 (length items - previewLines)

-- | A statement and what came of it.
data Statement = Statement
    { label :: Maybe Text
    -- ^ Shown before how long it took, for a statement the shell did not run itself: who ran it.
    , started :: Maybe Time.LocalTime
    , command :: Text
    -- ^ As it is typed, with its parentheses.
    , editable :: Bool
    -- ^ Whether the command can be edited, and run again by confirming it.
    , open :: Bool
    -- ^ Whether the outputs are open: each shows all of its lines, but for those in `flipped`.
    , commandOpen :: Bool
    -- ^ Whether the command, which a long one cuts short, is open, whatever `open` is.
    , flipped :: IntSet
    -- ^ The outputs (by their position) that are not as `open` has them: opened in a collapsed statement, collapsed in an open one.
    , took :: Maybe Time.NominalDiffTime
    , spinner :: Maybe Text
    -- ^ The frame of a spinner that the stamp shows in place of how long it took, while the statement runs.
    , outputs :: [Output]
    }

-- | The columns at the left of each output that hold its mark.
gutterWidth :: Int
gutterWidth = 2

outputMargin :: Int
outputMargin = 2

-- | Where a statement stands in a list of statements, which is sorted by it: those that still run first, then the others, the last to end first, given how late each ended (the larger, the later).
listing :: (Ord age) => Bool -> age -> Down (Bool, age)
listing running age = Down (running, age)

-- | The most lines of a running program's terminal that a collapsed statement shows: its last.
previewLines :: Int
previewLines = 5

-- | What the row above the last lines of a collapsed running program's terminal says, given how many lines there are more.
moreLines :: Int -> Text
moreLines n = "▸ " <> Text.pack (show n) <> " more lines"

-- | What a statement's widgets stand for: the whole statement, its command, or one of its outputs (by position), each selectable and opened or collapsed on its own.
data Part = Everything | CommandOnly | OutputAt Int

-- | The row of the window whose statement a key opens or collapses, and which part of it: Enter, with the cursor on the row's widget (all of its outputs), its command or one of its outputs.
toggling :: Window -> Key -> [Modifier] -> Maybe (Identity, Part)
toggling window key modifiers = case (window.focus, key, modifiers) of
    (OnWidget [Coordinates row _], KEnter, []) -> Just (row, Everything)
    (OnWidget (Coordinates row _ : Coordinates (Number 0) _ : _), KEnter, []) -> Just (row, CommandOnly)
    (OnWidget (Coordinates row _ : Coordinates (Number output) _ : _), KEnter, []) -> Just (row, OutputAt (output - 1))
    _ -> Nothing

-- | Whether an output is open, given its position: the statement is open, or the output is one that stays open, unless the output's own toggle says otherwise.
opened :: Statement -> Int -> Output -> Bool
opened statement index output = (statement.open || stayingOpen output) /= IntSet.member index statement.flipped
  where
    stayingOpen = \case
        Opened _ -> True
        Headed _ what -> stayingOpen what
        _ -> False

-- | Whether any part of the statement is open: its command or any of its outputs. Only then is it padded.
expanded :: Statement -> Bool
expanded statement = statement.commandOpen || or (zipWith (opened statement) [0 ..] statement.outputs)

-- | The statement with the part opened if it was collapsed and collapsed if it was open: the whole statement does that to all of its outputs at once, whatever each was, so that all are open or all are collapsed.
toggled :: Part -> Statement -> Statement
toggled part statement = case part of
    Everything
        | statement.open -> collapsedAll
        | otherwise -> statement{open = True, flipped = IntSet.empty}
    CommandOnly -> statement{commandOpen = not statement.commandOpen}
    OutputAt index
        | index < length statement.outputs -> statement{flipped = (if IntSet.member index statement.flipped then IntSet.delete else IntSet.insert) index statement.flipped}
        | otherwise -> statement
  where
    collapsedAll = statement{open = False, flipped = IntSet.fromList [index | (index, output) <- zip [0 ..] statement.outputs, opened statement{open = False, flipped = IntSet.empty} index output]}

-- | The statement as the row of a window of the width: its command, which is row 0, and each output, which is the row after its position. Paths are set in columns as `ls` sets them, a widget each, down each column and then across. A collapsed output is its `summary`, cut to a row.
widget :: Int -> Statement -> Widget
widget width statement = Branch (Grid (keyedRow (Number 0) [commandLeaf statement (textWidget Haskell statement.editable statement.command)] : [keyedRow (Number position) [output marker shown] | (position, (marker, shown)) <- zip [1 ..] (zip (markers (length outputs)) outputs)]) False False)
  where
    outputs = [if opened statement index what then rowOf Whole Nothing what else rowOf Collapsed Nothing (summary what) | (index, what) <- zip [0 ..] statement.outputs]
    rowOf collapse heading = \case
        Opened what -> rowOf collapse heading what
        Headed title what -> rowOf collapse (Just title) what
        Shown text -> Lines Ansi collapse heading "" (Text.dropWhileEnd (== '\n') text)
        Coded text -> Lines HaskellFlush collapse heading "" (Text.dropWhileEnd (== '\n') text)
        Written stamp text -> Lines Markdown collapse heading stamp text
        Blank rows -> Rows rows
        Listing directory entries -> Paths directory (inColumns width entries)
        Tabulated flows rows -> Lines (Columns flows) collapse heading "" (Text.intercalate "\n" (map (Text.intercalate "\t") rows))
        Diffed changes -> Lines Ansi collapse heading "" (colouredDiff changes)
    output marker shown = case shown of
        -- not wrapped: libvterm's rows are a column wider than wrapped text, which would split them and make the cell taller than what is painted over it
        Rows rows -> Leaf (plain Verbatim Whole (Text.intercalate "\n" rows)){gutter = gutterWidth, marker}
        Lines flow collapse heading stamp text -> Leaf (plain flow collapse text){gutter = gutterWidth, margin = outputMargin, marker, stamp, heading}
        Paths directory rows -> pathsWidget marker directory rows
    plain flow collapse text = set collapseL collapse (textWidget flow False text)

data Row = Lines Flow Collapse (Maybe Text) Text Text | Rows [Text] | Paths FilePath [[Entry]]

inColumns :: Int -> [Entry] -> [[Entry]]
inColumns width entries = transpose (chunks (max 1 ((length entries + perRow - 1) `div` perRow)) entries)
  where
    perRow = max 1 (width `div` (gutterWidth + maximum (1 : map (textWidth . Entry.label) entries) + 1))
    chunks size = unfoldr \case
        [] -> Nothing
        rest -> Just (splitAt size rest)

pathsWidget :: Maybe Char -> FilePath -> [[Entry]] -> Widget
pathsWidget marker directory rows = Branch (Grid (positional [[Leaf (pathLeaf (mark r c) entry) | (c, entry) <- zip [0 :: Int ..] row] | (r, row) <- zip [0 :: Int ..] rows]) False False)
  where
    mark r c
        | c > 0 = Nothing
        | r == 0 = marker
        | marker == Just '\9500' = Just '\9474'
        | otherwise = Nothing
    pathLeaf marked entry = (set collapseL Whole (textWidget (Listed [entry.kind]) False (Entry.label entry))){gutter = gutterWidth, marker = marked, key = if entry.directory then Just (Text.pack (directory </> entry.path)) else Nothing}

markers :: Int -> [Maybe Char]
markers count = replicate (count - 1) (Just '├') <> [Just '└' | count > 0]

commandLeaf :: Statement -> TextWidget -> Widget
commandLeaf statement leaf =
    Leaf
        (set collapseL (if statement.commandOpen then Whole else Collapsed) leaf)
            { gutter = 0
            , spread = expanded statement
            , stamp = stampOf statement
            }

stampOf :: Statement -> Text
stampOf statement =
    maybe "" (<> "  ") statement.label
        <> ( case (statement.took, statement.spinner) of
                (Just time, _) -> duration time
                (_, Just frame) -> Text.justifyRight 6 ' ' frame
                _ -> blankDuration
           )
        <> "  "
        <> maybe blankClock clock statement.started

-- | The statement's `widget` with only its stamp made anew, as when its spinner turns: its outputs aren't laid out again.
restamped :: Statement -> Widget -> Widget
restamped statement = \case
    Branch grid | first : rest <- grid.rows -> Branch (Grid (keyedRow first.key (map stamped first.widgets) : rest) grid.scrolls grid.spaced)
    other -> other
  where
    stamped = \case
        Leaf leaf -> Leaf leaf{stamp = stampOf statement}
        other -> other

blankDuration, blankClock :: Text
blankDuration = Text.replicate 6 " "
blankClock = Text.replicate 5 " "

-- | A time of day as the stamps of texts show it.
clock :: Time.LocalTime -> Text
clock = Text.pack . Time.formatTime Time.defaultTimeLocale "%H:%M"

duration :: Time.NominalDiffTime -> Text
duration took
    | seconds < 1 = shown (round (seconds * 1000)) "ms"
    | seconds < 60 = shown (round seconds) "s"
    | seconds < 3600 = shown (round seconds `div` 60) "m"
    | otherwise = shown (min 999 (round seconds `div` 3600)) "h"
  where
    seconds = realToFrac took :: Double
    shown :: Int -> Text -> Text
    shown number unit = Text.justifyRight 3 ' ' (Text.pack (show number)) <> " " <> Text.justifyLeft 2 ' ' unit
