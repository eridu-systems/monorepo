-- | The words the toolkit shows an app's user, in notices and clipboard errors: the one place to rewrite them.
module Hekhal.Internal.Message (
    noClipboard,
    clipboardProgramFailed,
    clipboardProgramDidNotFinish,
    nothingToCut,
    undoNotYet,
    redoNotYet,
    buildingRC,
    reloadedRC,
    serverStopped,
    serverSilent,
    terminalGone,
    noTerminal,
    notStartedAsServer,
    needsThreadedRuntime,
    scrolledToAll,
    scrolledToTop,
    scrolledToBottom,
    charsCopied,
    boundNames,
    binaryFile,
    specialFile,
    noSuchPage,
    noSuchLink,
) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | The window is on no desktop.
noClipboard :: Text
noClipboard = "there is no clipboard: neither $WAYLAND_DISPLAY nor $DISPLAY is set"

-- | The program's exit code and the start of what it said, which may be empty.
clipboardProgramFailed :: String -> Int -> Text -> Text
clipboardProgramFailed name code said = Text.pack name <> " failed (" <> Text.pack (show code) <> ")" <> (if Text.null said then "" else ": " <> said)

-- | The clipboard program did not finish.
clipboardProgramDidNotFinish :: String -> Text
clipboardProgramDidNotFinish name = Text.pack name <> " did not finish"

-- | The selection can't be cut.
nothingToCut :: Text
nothingToCut = "nothing there can be cut"

-- | Undo isn't there yet.
undoNotYet :: Text
undoNotYet = "undo: not yet"

-- | Redo isn't there yet.
redoNotYet :: Text
redoNotYet = "redo: not yet"

-- | Shown until the RC module is built and loaded, which takes a few seconds, more when it is the first time.
buildingRC :: FilePath -> Text
buildingRC path = "building " <> Text.pack path <> "..."

-- | The RC file was loaded again.
reloadedRC :: Text
reloadedRC = "rc.hs reloaded"

-- | The server a client was talking to went away.
serverStopped :: Text
serverStopped = "the hekhal server stopped"

-- | What a client says when its server has not said anything: nothing accepts on the socket, or what accepted is stuck.
serverSilent :: Int -> Text
serverSilent seconds = "the hekhal server has not answered in " <> Text.pack (show seconds) <> " seconds: nothing may be accepting on its socket (systemctl --user status hekhal.socket hekhal.service) or the server is stuck (see server.log in the state directory)"

-- | The terminal went away while a program had it.
terminalGone :: Text
terminalGone = "the terminal went away"

-- | A program was to be given the terminal, and the window has none.
noTerminal :: Text
noTerminal = "no terminal to give to a program"

-- | `--server` was run by hand.
notStartedAsServer :: Text
notStartedAsServer = "--server is run by the first hekhal, or by a socket unit that passes it its socket"

-- | The program was linked without `-threaded`.
needsThreadedRuntime :: Text
needsThreadedRuntime = "hekhal needs the threaded runtime: link the program with -threaded (the other blocks every thread of the window while one waits for a program it started)"

-- | The scroll shows everything.
scrolledToAll :: Text
scrolledToAll = "All"

-- | The scroll is at the top.
scrolledToTop :: Text
scrolledToTop = "Top"

-- | The scroll is at the bottom.
scrolledToBottom :: Text
scrolledToBottom = "Bot"

-- | How many characters a copy or a cut put on the clipboard.
charsCopied :: Int -> Text
charsCopied 1 = "1 char copied"
charsCopied count = Text.pack (show count) <> " chars copied"

-- | What a statement that bound names but showed nothing says.
boundNames :: [Text] -> Text
boundNames names = "bound " <> Text.intercalate ", " names

-- | The preview of a file that isn't text: its size in bytes.
binaryFile :: Integer -> Text
binaryFile size = "binary file, " <> Text.pack (show size) <> " bytes"

-- | The preview of what is neither a file nor a directory, a pipe or a device, which isn't read.
specialFile :: Text
specialFile = "(not a regular file)"

-- | A binding opens a page that the app wasn't given.
noSuchPage :: Text -> Text
noSuchPage name = "no page " <> name

-- | A link is followed that nothing is bound to.
noSuchLink :: Text -> Text
noSuchLink url = "nothing follows " <> url
