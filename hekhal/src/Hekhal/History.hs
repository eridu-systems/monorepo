-- | What an app's user has typed to it, kept in a file for each app. The file is `$XDG_STATE_HOME/hekhal/<app>/history`, or under `$HEKHAL_STATE_HOME` if that is set, for an app run with another state home than the user's, as a demo is. An entry is a quoted line, newest last; an entry typed again is newest again and is there once.
module Hekhal.History (
    load,
    append,
    stateDirectory,
) where

import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, doesFileExist, getXdgDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import Text.Read (readMaybe)

import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO

kept :: Int
kept = 1000

-- | The app's entries, newest first, each once.
load :: Text -> IO [Text]
load app = do
    path <- historyFile app
    exists <- doesFileExist path
    if exists then take kept . nub . reverse . mapMaybe (readMaybe . Text.unpack) . Text.lines <$> Text.IO.readFile path else pure []

-- | Puts an entry in the file, which is cut down to the entries kept when it has twice as many.
append :: Text -> Text -> IO ()
append app entry = do
    path <- historyFile app
    createDirectoryIfMissing True (takeDirectory path)
    Text.IO.appendFile path (Text.pack (show entry) <> "\n")
    written <- length . Text.lines <$> Text.IO.readFile path
    if written >= 2 * kept
        then load app >>= Text.IO.writeFile path . Text.unlines . map (Text.pack . show) . reverse
        else pure ()

historyFile :: Text -> IO FilePath
historyFile app = (\base -> base </> Text.unpack app </> "history") <$> stateDirectory

-- | The directory hekhal keeps what it remembers in: `$XDG_STATE_HOME/hekhal`, or `$HEKHAL_STATE_HOME/hekhal` if that is set.
stateDirectory :: IO FilePath
stateDirectory = do
    override <- lookupEnv "HEKHAL_STATE_HOME"
    maybe (getXdgDirectory XdgState "hekhal") (pure . (</> "hekhal")) override
