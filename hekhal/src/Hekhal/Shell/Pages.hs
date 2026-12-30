-- | The pages the shell comes with: the filesystem as Miller columns, whose moves change the working directory, and every statement run so far as a cell, newest first, and the bindings that open them.
module Hekhal.Shell.Pages (
    defaults,
    bindings,
    chdir,
    history,
) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, when)
import Data.Dynamic (fromDynamic, toDyn)
import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Time qualified as Time
import Replumb.Command qualified as Command
import Replumb.REPL qualified as REPL

import Dub.Key (Key (..), Modifier (..))
import Hekhal.Floating (drawFloating)
import Hekhal.Internal.Shell.Attached qualified as Attached
import Hekhal.Internal.Shell.Cells qualified as Cells
import Hekhal.Internal.Shell.Chdir qualified as Chdir
import Hekhal.Internal.Terminal.Emulator (Status (..))
import Hekhal.Miller qualified as Miller
import Hekhal.Monad (HekhalM, Mode (..), bind, openPage)
import Hekhal.Page
import Hekhal.Path (cdStatement)
import Hekhal.Statement qualified as Statement
import Hekhal.Terminal (Input (..))
import Hekhal.View (Layer (..), Rectangle (..), thinCursor)
import Hekhal.Window (Frame (..), copiedBetween, frame, handleKey, handleRelease, handleRepeat, unfocused)

-- | The two pages together, as the shell has them unless it is given others.
defaults :: [Page]
defaults = [chdir, history]

-- | `<Spc>c` opens the filesystem columns and `<Spc>h` the history.
bindings :: HekhalM ()
bindings = do
    bind Normal "<Spc>c" (openPage chdir.name)
    bind Normal "<Spc>h" (openPage history.name)

-- | The parent of the working directory, the directory and a preview of what is selected, `h` and `l` browse and Enter on a directory changes the working directory, `q` closes.
chdir :: Page
chdir = Page{name = "chdir", load = \context -> pure (chdirInstance context.directory Nothing)}

chdirInstance :: FilePath -> Maybe Chdir.Chdir -> Instance
chdirInstance directory columns = unchanged
  where
    unchanged =
        Instance
            { open = \width height -> (\opened -> chdirInstance directory (Just opened)) <$> Chdir.open width height directory
            , handle = \width height input -> case (input, columns) of
                (Custom (Moved moved), Just current)
                    | moved /= Chdir.workingDirectoryOf current -> do
                        reopened <- Chdir.open width height moved
                        pure (chdirInstance moved (Just reopened), [])
                (Custom (Moved moved), _) -> pure (chdirInstance moved columns, [])
                (Key key modifiers, Just current) -> pressed width height key modifiers current
                (KeyRepeat key modifiers, Just current) -> pressed width height key modifiers current
                _ -> pure (unchanged, [])
            , drawn = \focused width height -> Drawn [fst (drawFloating floating) | Just current <- [columns], floating <- Miller.columns width height (Chdir.focusedColumn current) [column{Miller.cursor = unfocused focused column.cursor} | column <- Chdir.columns current]] [] Nothing thinCursor Nothing []
            , window = Chdir.activeWindow <$> columns
            , place = Nothing
            , meters = ""
            , modal = False
            , quiet = False
            }
    pressed width height key modifiers current =
        Chdir.press width height key modifiers current >>= \case
            Chdir.Stay moved ->
                pure
                    ( chdirInstance directory (Just moved)
                    , [Copy text | text <- maybeToList (copiedBetween (Chdir.activeWindow current) (Chdir.activeWindow moved))] <> [Run (cdStatement (Chdir.workingDirectoryOf moved)) | Chdir.workingDirectoryOf moved /= Chdir.workingDirectoryOf current]
                    )
            Chdir.Close -> pure (chdirInstance directory Nothing, [Close])
            Chdir.Failed same why -> pure (chdirInstance directory (Just same), [Say why])

-- | The statements as cells, the latest five open to all of what they showed and each older one collapsed to its command and a summary of it (a cell that Enter opened or collapsed stays as it is left), which Enter toggles; `.` on a cell runs it again, and an edited command, confirmed, runs as a new cell. A statement that runs a program on the shell's terminal (`[sh'|…|]`) shows the terminal in its cell: what the program draws is drawn, a program on the alternate screen has the whole window, and what is typed goes to the program, the output's gutter a bar while it does, until Control and j, which leaves the program for the whole output widget (selected as any widget is: its keys are the shell's, and `c` copies the screen's text; Control and backslash types a Control and j to the program, which gets every other key as it is) or the end of the program, and Control and c goes to a running program even then, unless the cursor is on a running cell outside the program, where it cancels the statement (its programs are stopped), and does nothing anywhere else, as it never ends the shell; Control and k on the output (or its cell) types to the program again; Enter on the output opens or collapses it as any output, an open one showing the lines that scrolled off its terminal too once the statement has finished.
history :: Page
history = Page{name = "history", load}
  where
    load context = do
        REPL.inSession context.repl (Command.useTerminal (Attached.terminal (context.post . toDyn)))
        pure (historyInstance Cells.empty)

historyInstance :: Cells.Cells -> Instance
historyInstance !cells =
    Instance
        { open = \_ _ -> pure (historyInstance cells)
        , handle = \width height input -> do
            let (windowWidth, windowHeight) = (width, max 1 (height - 1))
                now new = historyInstance new
                changed f = pure (now (Cells.change windowWidth windowHeight f cells), [])
                pressed handle key modifiers =
                    let (moved, submitted) = Cells.press handle windowWidth windowHeight key modifiers cells
                     in pure (now moved, [Copy text | text <- maybeToList (copiedBetween (Cells.window cells) (Cells.window moved))] <> [Run text | text <- maybeToList submitted])
                typed attached key modifiers
                    | (key, modifiers) == (KChar 'j', [MCtrl]) = Attached.release attached >> refreshed (Cells.release cells)
                    | (key, modifiers) == (KChar '\\', [MCtrl]) = Attached.press attached (KChar 'j') [MCtrl] >> pure (now cells, [])
                    | otherwise = Attached.press attached key modifiers >> pure (now cells, [])
                fitted attached screen = do
                    let wanted = if screen.status.alternate then width else width - Statement.gutterWidth
                    when (screen.status.columns /= wanted || screen.status.rows /= height) (Attached.resize attached wanted height)
                refreshed current = do
                    updated <- foldM (\acc (index, attached) -> Attached.snapshot attached >>= \screen -> fitted attached screen >> pure (Cells.redrawn windowWidth windowHeight index screen acc)) current (Cells.terminals current)
                    pure (now updated, [])
                runningUnderCursor = Cells.runningUnderCursor cells
                runningTerminalUnderCursor = Cells.terminalOutputUnderCursor cells
            case input of
                Custom (Started _ text at) -> pure (now (Cells.add windowWidth windowHeight (Time.zonedTimeToLocalTime at) text cells), [])
                Custom (Spun ticks) -> pure (now (Cells.spinning ticks cells), [])
                Custom (Printed index stream text) -> pure (now (Cells.printing windowWidth windowHeight index stream text cells), [])
                Custom (Finished index took result) -> do
                    final <- traverse (\attached -> (,) <$> Attached.snapshot attached <*> Attached.takeScrollback attached) (Cells.terminalOf index cells)
                    let finished = Cells.finish windowWidth windowHeight index took (either Cells.Failed Cells.Succeeded result) final cells
                    pure (now finished, [])
                Custom (Posted dynamic) | Just event <- fromDynamic dynamic -> case event of
                    Attached.Appeared statement attached -> do
                        Attached.begin attached (width - Statement.gutterWidth) height
                        screen <- Attached.snapshot attached
                        pure (now (Cells.attach windowWidth windowHeight statement attached screen cells), [Raise])
                    Attached.Changed -> refreshed cells
                Resize _ _ -> do
                    mapM_ (\(_, attached) -> Attached.snapshot attached >>= fitted attached) (Cells.terminals cells)
                    changed (const id)
                Key key modifiers | Just attached <- Cells.capturing cells -> typed attached key modifiers
                KeyRepeat key modifiers | Just attached <- Cells.capturing cells -> typed attached key modifiers
                KeyRelease _ _ | Just _ <- Cells.capturing cells -> pure (now cells, [])
                Wheel column row rows | Just attached <- Cells.capturing cells, isJust (Cells.fullScreen cells) -> Attached.wheel attached column row rows >> pure (now cells, [])
                Wheel _ _ rows -> do
                    let scrolled = Cells.scroll windowWidth windowHeight rows cells
                    when (isNothing (Cells.capturing scrolled)) (traverse_ Attached.release (Cells.capturing cells))
                    pure (now scrolled, [])
                Key (KChar 'k') [MCtrl] | Just index <- runningTerminalUnderCursor -> traverse_ Attached.capture (lookup index (Cells.terminals cells)) >> pure (now (Cells.capture index cells), [])
                Key (KChar 'c') [MCtrl] | Just index <- runningUnderCursor -> pure (now cells, [Cancel index])
                Key key modifiers -> pressed handleKey key modifiers
                KeyRepeat key modifiers -> pressed handleRepeat key modifiers
                KeyRelease key modifiers -> changed (const (handleRelease key modifiers))
                Custom _ -> pure (now cells, [])
        , drawn = \focused width height -> case Cells.fullScreen cells of
            Just screen -> Drawn [Layer (Rectangle 0 0 width height) screen.rows] [] (if screen.status.cursorVisible then Just (screen.status.cursorColumn, screen.status.cursorRow) else Nothing) screen.status.cursorLook Nothing []
            Nothing ->
                let shown = frame (Cells.tree cells) width (max 1 (height - 1)) (unfocused focused (Cells.window cells))
                    (terminals, terminalCursor) = Cells.painted 1 focused shown cells
                 in Drawn (Layer (Rectangle 0 1 width (max 1 (height - 1))) shown.rows : terminals) [(path, area{top = area.top + 1}) | (path, area) <- shown.areas] (terminalCursor <|> ((\(x, y) -> (x, y + 1)) <$> shown.cursor)) (Cells.programCursorLook cells) shown.scrolled []
        , window = Just (Cells.window cells)
        , place = Nothing
        , meters = ""
        , modal = isJust (Cells.capturing cells)
        , quiet = True
        }
