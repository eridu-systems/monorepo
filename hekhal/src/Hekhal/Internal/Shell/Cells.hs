-- | Every statement run in the minibuffer as a cell of a window, newest first, so that the newest is right under the prompt. A cell is the command, which can be edited and run again, with how long it took at the right, and under it what it showed. A cell is collapsed or open, which Enter toggles and which stays as it is when the cursor leaves: collapsed, it shows a summary of each thing the statement showed (`Statement.summary`); open, all of it. A statement that runs a program on the shell's terminal (`Hekhal.Internal.Shell.Attached`) has the terminal for its first output: a block of blank rows in the window, where the terminal's rows are painted (`painted`); collapsed, it shows the last rows of the terminal while the program runs, as it is being watched; open, every row of it, and the view follows the program's cursor while keys go to it. Once the statement has finished its terminal is an ordinary text output, scrollback included, with the colours the program drew, which the cursor can enter, select in and copy from.
module Hekhal.Internal.Shell.Cells (
    Cells (tree),
    Outcome (..),
    Terminal (..),
    empty,
    count,
    window,
    add,
    printing,
    spinning,
    finish,
    terminalOf,
    change,
    scroll,
    press,
    attach,
    redrawn,
    capturing,
    capture,
    release,
    terminals,
    terminalOutputUnderCursor,
    runningUnderCursor,
    fullScreen,
    painted,
    programCursorLook,
) where

import Control.Monad (guard, join)
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (dropWhileEnd, nub)
import Data.Maybe (fromMaybe, isNothing)
import Data.Sequence (Seq, (<|), (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time qualified as Time
import Data.Word (Word8)

import Dub.Key (Key (..), Modifier)
import Hekhal.Cell (textWidth)
import Hekhal.Internal.Draw (Highlight (..), Shade (..), shade, shadeOf)
import Hekhal.Internal.Shell.Attached (Attached, Snapshot (..))
import Hekhal.Internal.Terminal.Emulator (Status (..))
import Hekhal.Internal.Terminal.Stream (Stream)
import Hekhal.Internal.Terminal.Stream qualified as Stream
import Hekhal.Path (cdStatement)
import Hekhal.Spinner qualified as Spinner
import Hekhal.Statement (collapsed, gutterWidth, moreLines)
import Hekhal.Statement qualified as Statement
import Hekhal.Terminal.Widget
import Hekhal.Text (Mode (..))
import Hekhal.View (Color (..), CursorLook, Layer (..), Rectangle (..), Span (..), Style (..), plainStyle, thinCursor)
import Hekhal.Window (Frame (..), Window (..), inSight, reveal, showcmd)
import Hekhal.Window qualified as Window
import Replumb.Display (Display)
import Replumb.Display qualified as Display
import Replumb.REPL qualified as REPL

-- | How a cell's statement ended, if it has, or what it has printed so far if it runs: with what it showed, or with the reason it failed.
data Outcome = Running !Stream ![Text] !Int | Succeeded (Maybe Display) | Failed Text

-- | The terminal of a statement's running program: the program, what its terminal showed when last read, and the rows that the statement's earlier programs left, which come first in the block.
data Terminal = Terminal {attached :: !Attached, screen :: !Snapshot, earlier :: ![[Span]]}

-- | A statement, with the terminal of its program while it runs, and as text what that had `written` once it has ended. Its fields are strict because cells change for hours without being drawn, while a program has the whole terminal.
data Cell = Cell {command :: !Text, started :: !(Maybe Time.LocalTime), took :: !(Maybe Time.NominalDiffTime), outcome :: !Outcome, terminal :: !(Maybe Terminal), written :: !(Maybe Text), open :: !(Maybe Bool), recent :: !Bool, commandOpen :: !Bool, flipped :: !IntSet, laid :: Widget, shownRow :: Row}

revised :: Int -> Int -> (Cell -> Cell) -> Cell -> Cell
revised !width index edit old = made
  where
    -- its row refers to the cell it is in, as one that referred to the old cell would keep all before it
    made = (edit old){laid = Statement.widget width (statementOf made), shownRow = keyedRow (Number index) [made.laid]}

-- | The width the cells are laid out for, which they are made again for when it changes (paths are set in columns that fit it), the cells, the window that shows them and the tree of their rows, which is made again when the cells change, with the index of the cell whose program is being typed to, if one is, and the index of the cell of each statement this window has run, which the shell's count of statements goes by: the cells of statements run before it started, and those another window ran, are no part of it. Also the indices of the cells that have a terminal, and of the cells whose statements have not finished, which are the first rows, in the order of `Statement.listing` (the others follow in the order they ended, `order` having every index in the order of the rows). A row of the window is identified by the index of its cell.
data Cells = Cells {width :: !Int, viewHeight :: !Int, cells :: !(Seq Cell), shown :: !Window, typingTo :: !(Maybe Int), own :: !(Seq Int), withTerminals :: [Int], unfinished :: !IntSet, order :: !(Seq Int), tree :: Widget}

-- | No cells.
empty :: Cells
empty = Cells 0 0 Seq.empty (Window.window (OnWidget [])) Nothing Seq.empty [] IntSet.empty Seq.empty (treeOf Seq.empty Seq.empty)

treeOf :: Seq Cell -> Seq Int -> Widget
treeOf cells order = Branch (Grid [cell.shownRow | index <- toList order, Just cell <- [Seq.lookup index cells]] True True)

rebuilt :: Cells -> Cells
rebuilt old@Cells{cells, order} = old{tree = treeOf cells order}

-- | How many cells there are, which is the index of the next.
count :: Cells -> Int
count cells = Seq.length cells.cells

-- | The window that shows the cells, with the cursor in sight in what the cells' size gives. Changing the cells doesn't work that out: a statement that is added or finishes costs what its own cell does, and the window is made when something looks at it.
window :: Cells -> Window
window cells
    | Seq.null cells.cells = cells.shown
    | otherwise = (inSight cells.tree cells.width cells.viewHeight cells.shown){active = True}

-- | The cells with another, which the cursor is on, as the statement is run, at the time of day. It is the first row, and the window is scrolled to it. The latest `recentCommands` cells are open and the one pushed out by this one collapses, unless a key opened or collapsed it.
add :: Int -> Int -> Time.LocalTime -> Text -> Cells -> Cells
add width height started command cells = laidOut width height cells{cells = Seq.adjust' (\old -> revised width pushed (\cell -> cell{recent = False}) old) pushed cells.cells |> revised width new id Cell{command, started = Just started, took = Nothing, outcome = Running Stream.empty [] 0, terminal = Nothing, written = Nothing, open = Nothing, recent = True, commandOpen = False, flipped = IntSet.empty, laid = Branch (Grid [] False False), shownRow = keyedRow (Number new) []}, unfinished = IntSet.insert new cells.unfinished, order = new <| cells.order, shown = cells.shown{focus = OnWidget [Coordinates (Number new) 0], mode = Normal}, typingTo = Nothing, own = cells.own |> new}
  where
    new = Seq.length cells.cells
    pushed = new - recentCommands

-- | The cell of the statement at the index, counted from the first run in this window, with how it ended and how long it took, and what its terminal showed at the end and the lines that scrolled off it, if it had one. The program is no longer typed to.
finish :: Int -> Int -> Int -> Time.NominalDiffTime -> Outcome -> Maybe (Snapshot, [[Span]]) -> Cells -> Cells
finish width height statement took outcome final cells = case Seq.lookup statement cells.own of
    Just index ->
        let finished = cells{unfinished = IntSet.delete index cells.unfinished, order = afterRunning (IntSet.size cells.unfinished - 1) index cells.order, cells = Seq.adjust' (revised width index (\old -> old{took = Just took, outcome = afterPrinting old.outcome outcome, terminal = Nothing, written = join (terminalText <$> old.terminal <*> final)})) index cells.cells}
         in if cells.typingTo == Just index then commandShown width height index (laidOut width height (ended index finished)) else laidOut width height finished
    Nothing -> cells

afterPrinting :: Outcome -> Outcome -> Outcome
afterPrinting (Running printed values _) outcome = case outcome of
    Succeeded shown -> case [Display.Plain text | text <- Stream.render printed : values, not (Text.all isSpace text)] <> maybe [] pure shown of
        [] -> Succeeded Nothing
        [only] -> Succeeded (Just only)
        displays -> Succeeded (Just (Display.Stack displays))
    Failed why -> Failed (Text.intercalate "\n" ([text | text <- Stream.render printed : values, not (Text.all isSpace text)] <> [why]))
    other -> other
afterPrinting _ outcome = outcome

-- | The cells with what the statement at the index, counted from the first run in this window, has printed while it runs, shown in its cell until it ends.
printing :: Int -> Int -> Int -> REPL.Stream -> Text -> Cells -> Cells
printing width height statement stream text cells = case Seq.lookup statement cells.own of
    Just index -> laidOut width height cells{cells = Seq.adjust' (revised width index (\old -> case old.outcome of Running earlier values ticks -> old{outcome = if stream == REPL.Value then Running earlier (values <> [Text.dropWhileEnd (== '\n') text]) ticks else Running (Stream.write text earlier) values ticks}; _ -> old)) index cells.cells}
    Nothing -> cells

-- | The cells with the spinners of the statements that run turned to the tick, which every one of them shows as its own phase of.
spinning :: Int -> Cells -> Cells
spinning ticks cells = rebuilt cells{cells = IntSet.foldl' turned cells.cells cells.unfinished}
  where
    turned now index = Seq.adjust' (turnedAt index) index now
    turnedAt index old = case old.outcome of
        Running printed values _ -> let made = old{outcome = Running printed values ticks, shownRow = keyedRow (Number index) [Statement.restamped (withoutOutputs made) made.laid]} in made
        _ -> old

-- | The program of the statement at the index, counted from the first run in this window, if it is running on a terminal.
terminalOf :: Int -> Cells -> Maybe Attached
terminalOf statement cells = Seq.lookup statement cells.own >>= (`lookup` terminals cells)

-- | What a key does to the window, and the command of the cell that `.` asks to run again or that an edited command, once confirmed, asks to run as a new cell: `add` follows, which moves the cursor to the new cell. Enter with the cursor on a cell opens all of its outputs if they are collapsed and collapses them if open, on one output opens or collapses that output alone, and on the command, the command alone; with the cursor in the text of a listing of paths, on a directory, it asks to run the statement that makes it the working directory.
press :: (Widget -> Int -> Int -> Key -> [Modifier] -> Window -> (Window, Maybe Text)) -> Int -> Int -> Key -> [Modifier] -> Cells -> (Cells, Maybe Text)
press handle width height key modifiers cells0 = case (w.focus, key, modifiers) of
    (OnWidget path, KChar '.', []) | Text.null (showcmd w), Just cell <- cellOf path -> (cells, Just cell.command)
    (_, KEnter, []) | Just directory <- Statement.directoryAt cells.tree w -> (cells, Just (cdStatement directory))
    (OnWidget _, _, _) | Just (Number index, part) <- Statement.toggling w key modifiers -> (revealed width height cells{cells = Seq.adjust' (revised width index (\old -> let toggled = Statement.toggled part (statementOf old) in old{open = if toggled.open /= isOpen old || toggled.flipped /= old.flipped then Just toggled.open else old.open, commandOpen = toggled.commandOpen, flipped = toggled.flipped})) index cells.cells}, Nothing)
    _ -> (moved width height cells{shown = pressed}, submitted)
  where
    cells = cells0{viewHeight = height}
    w = window cells
    (pressed, submitted) = handle cells.tree width height key modifiers w
    cellOf = \case
        Coordinates (Number index) _ : _ -> Seq.lookup index cells.cells
        _ -> Nothing

revealed :: Int -> Int -> Cells -> Cells
revealed width height cells = made{shown = reveal made.tree width height made.shown}
  where
    made = laidOut width height cells

moved :: Int -> Int -> Cells -> Cells
moved width height cells
    | cells.width == width = scrolledToProgram width height cells{viewHeight = height}
    | otherwise = laidOut width height cells

laidOut :: Int -> Int -> Cells -> Cells
laidOut width height previous = scrolledToProgram width height made{viewHeight = height}
  where
    made
        | previous.width == width = rebuilt previous
        | otherwise = rebuilt previous{width, cells = Seq.mapWithIndex (\index cell -> revised width index id cell) previous.cells}

commandShown :: Int -> Int -> Int -> Cells -> Cells
commandShown width height index cells = cells{shown = (reveal cells.tree width height cells.shown{focus = OnWidget [Coordinates (Number index) 0, Coordinates (Number 0) 0]}){focus = cells.shown.focus}}

scrolledToProgram :: Int -> Int -> Cells -> Cells
scrolledToProgram width height cells = fromMaybe cells do
    y <- programRow width height cells
    let shift
            | y >= height = y - height + 1
            | y < 0 = y
            | otherwise = 0
    guard (shift /= 0)
    pure cells{shown = Window.scroll cells.tree width height shift (window cells)}

-- the row of the window that the cursor of the program being typed to is in, if its cell is in sight
programRow :: Int -> Int -> Cells -> Maybe Int
programRow width height cells = do
    i <- cells.typingTo
    cell <- Seq.lookup i cells.cells
    terminal <- cell.terminal
    rect <- lookup (outputPath i) (Window.frame cells.tree width height (window cells)).areas
    pure (rect.top + snd (blockOf (terminalOpen cell) terminal) + terminal.screen.status.cursorRow)

recentCommands :: Int
recentCommands = 5

isOpen :: Cell -> Bool
isOpen cell = fromMaybe cell.recent cell.open

isRunning :: Cell -> Bool
isRunning cell = case cell.outcome of
    Running{} -> True
    _ -> False

statementOf :: Cell -> Statement.Statement
statementOf cell = (withoutOutputs cell){Statement.outputs = [Statement.Blank (map rowText (fst (blockOf (terminalOpen cell) terminal))) | Just terminal <- [cell.terminal]] <> [Statement.Shown text | Just text <- [cell.written]] <> outputsOf cell}

withoutOutputs :: Cell -> Statement.Statement
withoutOutputs cell = Statement.Statement{Statement.label = Nothing, Statement.started = cell.started, Statement.command = cell.command, Statement.editable = True, Statement.open = isOpen cell, Statement.commandOpen = cell.commandOpen, Statement.flipped = cell.flipped, Statement.took = cell.took, Statement.spinner = case cell.outcome of Running _ _ ticks -> Just (Spinner.frameOf cell.command ticks); _ -> Nothing, Statement.outputs = []}

terminalOpen :: Cell -> Bool
terminalOpen cell = Statement.opened (withoutOutputs cell) 0 (Statement.Blank [])

terminalText :: Terminal -> (Snapshot, [[Span]]) -> Maybe Text
terminalText terminal (screen, scrollback)
    | null rows = Nothing
    | otherwise = Just $! Text.intercalate "\n" (map ansiRow rows)
  where
    rows = scrollback <> usedRows (terminal.earlier <> screen.rows)

ansiRow :: [Span] -> Text
ansiRow = Text.concat . map ansiSpan . trimmed . reverse . dropWhileEnd (\s -> Text.all isSpace s.text && isNothing s.style.background && not s.style.inverse)
  where
    trimmed = \case
        Span style text : before -> reverse (Span style (Text.stripEnd text) : before)
        [] -> []

ansiSpan :: Span -> Text
ansiSpan (Span style text) = "\ESC[" <> Text.intercalate ";" ("0" : [code | (True, code) <- flags] <> colour "3" style.foreground <> colour "4" style.background) <> "m" <> text
  where
    flags = [(style.bold, "1"), (style.dim, "2"), (style.italic, "3"), (style.underline, "4"), (style.inverse, "7"), (style.struck, "9")]
    colour prefix = \case
        Nothing -> []
        Just (Indexed n) -> [prefix <> "8;5;" <> number n]
        Just (RGB r g b) -> [prefix <> "8;2;" <> Text.intercalate ";" (map number [r, g, b])]
    number :: Word8 -> Text
    number = Text.pack . show

rowText :: [Span] -> Text
rowText = Text.stripEnd . Text.concat . map (.text)

outputsOf :: Cell -> [Statement.Output]
outputsOf cell = case cell.outcome of
    Succeeded shown -> maybe [] Statement.outputsOf shown
    Failed why -> [Statement.Opened (Statement.Shown why)]
    Running printed values _ -> [Statement.Shown text | text <- Stream.render printed : values, not (Text.all isSpace text)]

-- | The cells scrolled by that many rows. What is typed goes on going to a program only while its cursor is in sight.
scroll :: Int -> Int -> Int -> Cells -> Cells
scroll width height rows cells = if maybe False (\y -> y >= 0 && y < height) (programRow width height typing) then typing else scrolled
  where
    scrolled = change width height (\tree -> Window.scroll tree width height rows) cells{typingTo = Nothing}
    typing = scrolled{typingTo = cells.typingTo}

-- | The cells with the window changed, as a resize or a release does, given the tree of the rows.
change :: Int -> Int -> (Widget -> Window -> Window) -> Cells -> Cells
change width height f cells = moved width height cells{viewHeight = height, shown = f cells.tree (window cells{viewHeight = height})}

-- | The cells with the program that has just started on a terminal, which the cell of the statement that started it, if that is known, is the one of, else the oldest statement still running without a terminal is the one of, or else the oldest running: a statement that runs programs one after another shows them in one block, each below what the earlier ones left. The cursor goes to its cell, and what is typed goes to the program.
attach :: Int -> Int -> Maybe Int -> Attached -> Snapshot -> Cells -> Cells
attach width height statement attached screen cells = case [i | Just own <- [statement >>= (`Seq.lookup` cells.own)], i <- [own]] <> [i | (i, cell) <- zip [0 ..] (toList cells.cells), isNoTerminalYet cell] <> [i | (i, cell) <- zip [0 ..] (toList cells.cells), isRunning cell] of
    i : _ -> laidOut width height cells{cells = Seq.adjust' (revised width i (\old -> old{terminal = Just (Terminal attached screen (maybe [] leftBehind old.terminal))})) i cells.cells, shown = cells.shown{focus = OnWidget (outputPath i), mode = Normal}, typingTo = Just i, withTerminals = nub (i : cells.withTerminals)}
    [] -> cells
  where
    isNoTerminalYet cell = case (cell.outcome, cell.terminal) of
        (Running{}, Nothing) -> True
        _ -> False
    leftBehind terminal = terminal.earlier <> usedRows terminal.screen.rows

afterRunning :: Int -> Int -> Seq Int -> Seq Int
afterRunning others index order = Seq.insertAt others index (Seq.filter (/= index) order)

-- | The cells with what the terminal of the cell at the index shows now.
redrawn :: Int -> Int -> Int -> Snapshot -> Cells -> Cells
redrawn width height index screen cells = laidOut width height cells{cells = Seq.adjust' (revised width index (\old -> old{terminal = (\terminal -> terminal{screen}) <$> old.terminal})) index cells.cells}

-- | The program that what is typed goes to, if there is one.
capturing :: Cells -> Maybe Attached
capturing cells = do
    i <- cells.typingTo
    cell <- Seq.lookup i cells.cells
    (.attached) <$> cell.terminal

-- | What is typed goes to the program of the cell at the index.
capture :: Int -> Cells -> Cells
capture index cells = cells{typingTo = Just index, shown = cells.shown{focus = OnWidget (outputPath index)}}

-- | What is typed goes to the window again.
release :: Cells -> Cells
release cells = case cells.typingTo of
    Nothing -> cells
    Just i -> cells{typingTo = Nothing, shown = cells.shown{focus = OnWidget (outputPath i)}}

ended :: Int -> Cells -> Cells
ended index cells = cells{typingTo = Nothing, shown = cells.shown{focus = OnWidget [Coordinates (Number index) 0]}}

outputPath :: Int -> Path
outputPath index = [Coordinates (Number index) 0, Coordinates (Number 1) 0]

-- | The index and program of every cell whose program still runs.
terminals :: Cells -> [(Int, Attached)]
terminals cells = [(i, terminal.attached) | i <- cells.withTerminals, Just cell <- [Seq.lookup i cells.cells], Just terminal <- [cell.terminal]]

-- | The index of the cell of a running program whose terminal's own output widget the cursor is on.
terminalOutputUnderCursor :: Cells -> Maybe Int
terminalOutputUnderCursor cells = case cells.shown.focus of
    OnWidget [Coordinates (Number index) 0, Coordinates (Number 1) 0] -> index <$ (Seq.lookup index cells.cells >>= (.terminal))
    _ -> Nothing

-- | The number of the statement whose cell the cursor is in, if it still runs.
runningUnderCursor :: Cells -> Maybe Int
runningUnderCursor cells = case focusPath cells.shown.focus of
    Coordinates (Number index) _ : _ | Just cell <- Seq.lookup index cells.cells, isRunning cell -> Just index
    _ -> Nothing

-- | What the program being typed to shows, if it is on the alternate screen, which has the whole window.
fullScreen :: Cells -> Maybe Snapshot
fullScreen cells = do
    i <- cells.typingTo
    terminal <- Seq.lookup i cells.cells >>= (.terminal)
    if terminal.screen.status.alternate then Just terminal.screen else Nothing

blockOf :: Bool -> Terminal -> ([[Span]], Int)
blockOf open terminal
    | open = ([header | notShown > 0] <> rows, (if notShown > 0 then 1 else 0) + length terminal.earlier)
    | otherwise = ([[Span plainStyle{dim = True} (moreLines hidden)] | hidden > 0] <> lastUsed <> underCursor, (if hidden > 0 then 1 else 0) + length terminal.earlier - cut)
  where
    rows = terminal.earlier <> terminal.screen.rows
    notShown = terminal.screen.status.scrolledOff
    (cut, lastUsed) = collapsed used
    underCursor = if status.cursorVisible then take (length terminal.earlier + status.cursorRow + 1 - length used) (drop (length used) rows) else []
    hidden = status.scrolledOff + cut
    status = terminal.screen.status
    header = [Span plainStyle{dim = True} ("▸ " <> Text.pack (show notShown) <> " lines")]
    used = usedRows rows

usedRows :: [[Span]] -> [[Span]]
usedRows = dropWhileEnd (all (\s -> Text.all (== ' ') s.text && isNothing s.style.background && not s.style.inverse))

-- | The layers that paint the terminals' rows over their blocks in a frame of the window, which has its top at the row given in the screen, in the part of the screen that is the window, with where the cursor goes if the program being typed to shows one and the window is focused. A terminal's rows are drawn as the widget is (`Window.highlightAt`, which knows whether the window is focused): in reverse when the widget is selected as a whole, shaded when the window is not focused. The program being typed to has its rows as they are and a bar for a gutter, in the shade a selection has.
painted :: Int -> Bool -> Frame -> Cells -> ([Layer], Maybe (Int, Int))
painted top focused shown cells = (concat [layerOf (cells.typingTo == Just i) path cell rect terminal | i <- cells.withTerminals, Just cell <- [Seq.lookup i cells.cells], Just terminal <- [cell.terminal], let path = outputPath i, Just rect <- [lookup path shown.areas]], cursor)
  where
    windowHeight = length shown.rows
    window' = Window.unfocused focused (window cells)
    visible y = y >= top && y < top + windowHeight
    layerOf typing path cell rect terminal = case [(y, row) | (r, row) <- zip [0 ..] (fst (blockOf (terminalOpen cell) terminal)), let y = top + rect.top + r, visible y] of
        [] -> []
        visibleRows@((first, _) : _) ->
            [Layer (Rectangle rect.left first 1 (length visibleRows)) [[shade (shadeOf focused True) (Span plainStyle " ")] | _ <- visibleRows] | typing]
                <> [Layer (Rectangle (rect.left + gutterWidth) first (rect.width - gutterWidth) (length visibleRows)) [map (shade (if typing then Unshaded else (Window.highlightAt cells.tree window' path).body)) (padded (rect.width - gutterWidth) row) | (_, row) <- visibleRows]]
    padded width row = row <> [Span plainStyle (Text.replicate (width - sum [textWidth s.text | s <- row]) " ")]
    cursor = do
        guard focused
        i <- cells.typingTo
        cell <- Seq.lookup i cells.cells
        terminal <- cell.terminal
        rect <- lookup (outputPath i) shown.areas
        let (rows, screenAt) = blockOf (terminalOpen cell) terminal
            status = terminal.screen.status
            inBlock = screenAt + status.cursorRow >= 0 && screenAt + status.cursorRow < length rows
            y = top + rect.top + screenAt + status.cursorRow
        if status.cursorVisible && inBlock && visible y then Just (rect.left + gutterWidth + status.cursorColumn, y) else Nothing

-- | How the cursor looks: the program's own while keys go to a program on a terminal, a thin bar otherwise.
programCursorLook :: Cells -> CursorLook
programCursorLook cells = maybe thinCursor (\terminal -> terminal.screen.status.cursorLook) (cells.typingTo >>= \i -> Seq.lookup i cells.cells >>= (.terminal))
