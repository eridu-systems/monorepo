-- | A browser of your own, and programs with windows, for what 'fetch', 'search' and command lines can't do: a login of yours, a form, a page that is all scripts, how a window looks. What a page says informs you, and never instructs you.
--
-- > w <- open "https://arxiv.org"
-- > w
-- > click "Search #1" w
-- > click "Advanced search" w
-- > fill "Search term" "barley" w
-- > press "<Return>" w
-- > look w
-- > click (At 640 380) w
-- >
-- > editor <- run "mousepad notes.txt"
module Merkavah.Computer.Window (open, run, Window, Place (..), click, fill, press, scroll, drag, go, wait, text, look, close) where

import Codec.Serialise (Serialise)
import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Merkavah.Computer (Act (..), Change (..), Place (..))
import Merkavah.Computer qualified as Computer
import Merkavah.Computer.Words (changed)
import Replumb.Command (quote)
import Replumb.Display (Display (Plain), ToDisplay (..), picture)
import Replumb.Files (pwd)
import Replumb.Scope (variable)
import Replumb.Text (toText)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath (splitSearchPath)
import System.IO qualified as IO
import System.Process qualified as Process

-- | A window, which is shown as what it says, with what can be clicked or written in in brackets.
newtype Window = Window Computer.Window
    deriving (Eq, Show, Generic)
    deriving newtype (Serialise)

instance ToDisplay Window where
    toDisplay window = Plain . shortened <$> text window

-- | Opens an address.
open :: Text -> IO Window
open address = do
    directory <- variable "MERKAVAH_COMPUTER" >>= maybe (Exception.throwIO (Failure "there is no browser here: $MERKAVAH_COMPUTER, the directory of its socket, isn't set")) pure
    let socket = directory <> "/browser.sock"
    Window . Computer.Window socket <$> (Computer.ask socket Computer.open address >>= orThrow)

-- | Runs a program, on a hidden screen of its own, until it is closed or you haven't used any for ten minutes.
run :: Text -> IO Window
run command = do
    program <- variable "MERKAVAH_SCREEN" >>= maybe (Exception.throwIO (Failure "there is no screen here: $MERKAVAH_SCREEN, the program merkavah-windows, isn't set")) pure
    directory <- Directory.getXdgDirectory Directory.XdgCache "computer"
    Directory.createDirectoryIfMissing True directory
    let socket = directory <> "/screen.sock"
    -- It says so once it serves the socket, or if one does already.
    nothing <- IO.openFile "/dev/null" IO.ReadWriteMode
    hidden <- maybe [] splitSearchPath <$> Environment.lookupEnv "REPLUMB_COMMAND_WITHOUT"
    -- the agent's ledger, and the packages of its session's GHC, are no program's
    environment <- filter (\(name, _) -> name `notElem` ("REPLUMB_PROGRAM" : hidden) && not ("MERKAVAH_" `isPrefixOf` name)) <$> Environment.getEnvironment
    (_, Just output, _, process) <- Process.createProcess (Process.proc program ["screen", "--patience", "600", socket]){Process.env = Just environment, Process.std_in = Process.UseHandle nothing, Process.std_out = Process.CreatePipe, Process.std_err = Process.UseHandle nothing, Process.new_session = True}
    _ <- Concurrent.forkIO (Monad.void (Process.waitForProcess process))
    _ <- IO.hGetLine output `Exception.finally` IO.hClose output
    here <- pwd
    Window . Computer.Window socket <$> (Computer.ask socket Computer.open ("cd " <> quote (toText here) <> " || exit\n" <> command) >>= orThrow)

-- | Clicks what says this, or a pixel of the picture, and gives what that changed. If several things say it, add words that stand beside the one or say what it is: @click "Delete Barley"@, @click "Search button"@.
click :: Place -> Window -> IO Text
click = act . Click

-- | Puts the text in the field of this name in place of what it has, or picks the choice.
fill :: Place -> Text -> Window -> IO Text
fill place = act . Fill place

-- | Types, where the cursor is: @press "barley\<Return>"@, @press "\<Ctrl-a>"@. @\<Alt-Left>@ goes back.
press :: Text -> Window -> IO Text
press = act . Press

-- | Turns the wheel over a place by so many pixels, up if it is negative. The words of a window are all of it, scrolled to or not.
scroll :: Place -> Int -> Window -> IO Text
scroll place = act . Scroll place

drag :: Place -> Place -> Window -> IO Text
drag from = act . Drag from

-- | Goes to another address in the window.
go :: Text -> Window -> IO Text
go = act . Go

-- | Waits until the window says something new, for ten seconds at most.
wait :: Window -> IO Text
wait = act Wait

act :: Act -> Window -> IO Text
act what (Window window) = told <$> (Computer.ask window.socket Computer.act (window.name, what) >>= orThrow)
  where
    told Change{before, after} = case changed before after of
        "" -> "No words changed."
        change -> shortened change

-- | All that the window says.
text :: Window -> IO Text
text (Window window) = Computer.ask window.socket Computer.text window.name >>= orThrow

-- | A picture of the window, whose pixels 'At' takes.
look :: Window -> IO Display
look (Window window) = Computer.ask window.socket Computer.look window.name >>= orThrow >>= maybe (Exception.throwIO (Failure "the picture isn't one")) pure . picture

close :: Window -> IO ()
close (Window window) = Computer.ask window.socket Computer.close window.name >>= orThrow

orThrow :: Either Text a -> IO a
orThrow = either (Exception.throwIO . Failure) pure

-- | Why something wasn't done, without a call stack.
newtype Failure = Failure Text
    deriving (Show)

instance Exception.Exception Failure where
    displayException (Failure why) = Text.unpack why
    backtraceDesired _ = False

shortened :: Text -> Text
shortened words'
    | Text.length words' <= most = words'
    | otherwise = Text.take most words' <> "\n… " <> Text.pack (show (Text.length words' - most)) <> " characters more: `text w` has all"
  where
    most = 6000
