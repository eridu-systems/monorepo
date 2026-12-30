-- | What the shell app (`Hekhal.Shell`) is made of: pages, each opened by a key binding (`Hekhal.Monad.openPage`). A page has a state of its own, kept for as long as the shell runs and told of what happens to the shell, and while it is the one the cursor is in, it takes the keys and draws below the status line. The filesystem columns and the history view are pages (`Hekhal.Shell.Pages`); an app adds its own to the list the shell is given.
module Hekhal.Page (
    Page (..),
    PageName (..),
    Context (..),
    Instance (..),
    Happening (..),
    Effect (..),
    Drawn (..),
) where

import Data.Dynamic (Dynamic)
import Data.String (IsString)
import Data.Text (Text)
import Data.Time (NominalDiffTime, ZonedTime)
import Replumb.Display (Display)
import Replumb.REPL qualified as REPL

import Hekhal.Terminal (Capabilities, Input)
import Hekhal.Terminal.Widget (Path)
import Hekhal.View (CursorLook, Layer, Placement, Rectangle)
import Hekhal.Window (Window)

-- | A page: what a binding opens it by, and how it starts.
data Page = Page {name :: PageName, load :: Context -> IO Instance}

-- | The name of a page, which is what `openPage` goes by.
newtype PageName = PageName Text
    deriving (Eq, Ord, Show)
    deriving newtype (IsString)

-- | What a page starts with: the shell's REPL, the directory it is in, what the terminal can show, and a way to give the shell an event of the page's own, which comes back to every page as `Posted`.
data Context = Context {repl :: REPL.REPL IO, directory :: FilePath, capabilities :: Capabilities, post :: Dynamic -> IO ()}

-- | A page as it is now. Sizes are those of the whole screen, whose first row is the status line, which the shell draws; a page draws, in the screen's own columns and rows, the rest.
data Instance = Instance
    { open :: Int -> Int -> IO Instance
    -- ^ The page, as it is once it is opened.
    , handle :: Int -> Int -> Input Happening -> IO (Instance, [Effect])
    -- ^ What an input does: keys, repeats, releases and the wheel only while the page is the one the cursor is in; the size and what happens to the shell always.
    , drawn :: Bool -> Int -> Int -> Drawn
    -- ^ What the page shows, given whether the cursor is in it: a page that isn't focused draws its cursor and selections dimmed (`Hekhal.Window.unfocused`).
    , window :: Maybe Window
    -- ^ The window the cursor is in, which gives the status line its mode, what is typed of a command, and says whether keys are text.
    , place :: Maybe [Text]
    -- ^ Where the page is, as segments, if that is not the shell's working directory, which the status line shows instead.
    , meters :: Text
    -- ^ What the status line shows between the place and the mode, such as usage.
    , modal :: Bool
    -- ^ Whether the page keeps every key, bound ones too, until it closes.
    , quiet :: Bool
    -- ^ Whether the page shows what statements show, which the shell then leaves out of its toasts.
    }

-- | What happened to the shell, which every page is told: a statement that was run (its number, what was typed and when), and what it printed while it ran, how many times the spinners of the statements that run have turned, how it ended (what it showed, or why it failed), where the REPL's directory is now, an event some page or binding gave the shell, or that the RC module was loaded again, which discards what a page bound in the interpreter.
data Happening
    = Started Int Text ZonedTime
    | Finished Int NominalDiffTime (Either Text (Maybe Display))
    | Printed Int REPL.Stream Text
    | Spun Int
    | Moved FilePath
    | Posted Dynamic
    | Reloaded

-- | What a page asks of the shell: to say something in a toast, to put text on the clipboard, to run a statement, to cancel the running statement of that number (its programs are stopped), to be raised, which puts the cursor in the page, or to close, which gives the cursor back to the page that was before it.
data Effect = Say Text | Copy Text | Run Text | Cancel Int | Raise | Close

-- | What a page shows: layers over the status line's screen, the places of its widgets, where the terminal's cursor goes, how far its window has scrolled, which the status line says, and the pictures it places.
-- | What a page shows: layers over the status line's screen, the places of its widgets, where the terminal's cursor goes and how it looks, how far its window has scrolled, which the status line says, and the pictures it places.
data Drawn = Drawn {painted :: [Layer], placed :: [(Path, Rectangle)], cursorAt :: Maybe (Int, Int), cursorLook :: CursorLook, scrolled :: Maybe (Int, Int, Int), images :: [Placement]}
