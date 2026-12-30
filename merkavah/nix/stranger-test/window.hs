-- | Runs a command on a terminal of the desktop of hekhal/nix/test-desktop.nix, and does in the window that it opens what a person would. It reads the window as a screen reader does.
--
-- @window PICTURES COMMAND [TEXT KEYS]... LAST@: the keys of each are typed once the window says its text, of which there is a picture first. @<Return>@ is a key, and @paste:TEXT@ pastes.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (readTVarIO)
import Control.Monad (unless, when)
import Data.Foldable (for_, traverse_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO.Utf8 qualified as Text
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.Environment (getArgs, getEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (IOMode (..), openFile)
import System.Posix.User (getRealUserID)
import System.Process
import System.Timeout (timeout)
import Terminal

main :: IO ()
main = do
    inUTF8
    pictures : command : script <- getArgs
    createDirectoryIfMissing True pictures
    display <- (</>) <$> getEnv "XDG_RUNTIME_DIR" <*> getEnv "WAYLAND_DISPLAY"
    setEnv "WAYLAND_DISPLAY" display
    -- a person's desktop has the drivers that the machine has, and their own systemd
    traverse_ unsetEnv ["VK_DRIVER_FILES", "LIBGL_ALWAYS_SOFTWARE", "LIBGL_DRIVERS_PATH", "GBM_BACKENDS_PATH", "__EGL_VENDOR_LIBRARY_FILENAMES", "SDL_VIDEO_DRIVER"]
    user <- getRealUserID
    setEnv "XDG_RUNTIME_DIR" ("/run/user/" <> show user)
    -- a desktop has a keyboard all the time, and this one only while a wtype runs: a window that has just been given one misses its first keys
    withCreateProcess (proc "wtype" ["-s", "100000000"]) \_ _ _ _ -> do
        terminal <- onTerminal command
        let (steps, end) = pairs script
            said = plain . decodeUtf8Lenient <$> readTVarIO terminal.seen
            picture name = threadDelay 1_000_000 >> callProcess "grim" [pictures </> name <> ".png"]
            wait text = getMonotonicTime >>= \start -> waitSince start (Text.pack text)
            waitSince start text = do
                now <- shown
                unless (text `Text.isInfixOf` now) do
                    late <- (> start + 300) <$> getMonotonicTime
                    when late do
                        picture "failed"
                        log' <- windowLog
                        output <- said
                        Text.putStrLn (Text.intercalate "\n" [output, log', "The window says:", now, "This never came: " <> text])
                        exitFailure
                    threadDelay 500_000
                    waitSince start text
        for_ (zip [1 :: Int ..] steps) \(number, (text, keys)) -> do
            wait text
            picture (drop 1 (show (100 + number)))
            traverse_ press (partsOf (Text.pack keys))
        traverse_ wait end
        picture "last"
        said >>= Text.putStrLn
        shown >>= Text.putStrLn

shown :: IO Text
shown = Text.replace "\\n" " " . Text.pack . fromMaybe "" <$> timeout 20_000_000 ((\(_, out, _) -> out) <$> readProcessWithExitCode "hekhal-test-reader" [] "")

windowLog :: IO Text
windowLog = do
    file <- (</> ".cache/merkavah/window.log") <$> getHomeDirectory
    there <- doesFileExist file
    if there then Text.readFile file else pure ""

-- | Keys that have a name, as @<Return>@, and the text between them.
partsOf :: Text -> [Text]
partsOf keys = case Text.breakOn "<" keys of
    (text, "") -> [text]
    (text, key) -> let (name, later) = Text.breakOn ">" key in text : name <> ">" : partsOf (Text.drop 1 later)

press :: Text -> IO ()
press part
    | Text.null part = pure ()
    | Just text <- Text.stripPrefix "paste:" part = do
        nowhere <- openFile "/dev/null" WriteMode
        withCreateProcess (proc "wl-copy" [Text.unpack text]){std_out = UseHandle nowhere, std_err = UseHandle nowhere} \_ _ _ process -> () <$ waitForProcess process
        callProcess "wtype" ["-s", "300", "-M", "ctrl", "v", "-m", "ctrl"]
    | Just name <- Text.stripSuffix ">" =<< Text.stripPrefix "<" part = callProcess "wtype" ["-s", "300", "-k", Text.unpack name]
    -- one key after the other: typed at once, a colon has come out as a semicolon, its shift too late
    | otherwise = callProcess "wtype" ["-s", "300", "-d", "10", Text.unpack part]
