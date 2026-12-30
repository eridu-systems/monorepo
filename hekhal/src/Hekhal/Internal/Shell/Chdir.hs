-- | The filesystem as Miller columns (`Hekhal.Miller.Navigator`): the directory and what is selected in it, with the parent's column while its directory has been visited. `.` shows or hides hidden entries; Enter on a directory changes the working directory (the REPL's) to it and leaves the columns where they are.
module Hekhal.Internal.Shell.Chdir (
    Chdir,
    Choice (..),
    open,
    press,
    workingDirectoryOf,
    columns,
    focusedColumn,
    activeWindow,
) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as ByteString
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Directory (getFileSize, listDirectory)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.Posix.Files (getFileStatus, isRegularFile)

import Dub.Key (Key (..), Modifier)
import Hekhal.Internal.Message qualified as Message
import Hekhal.Miller (Column)
import Hekhal.Miller.Navigator (Item (..), Navigator, Source (..))
import Hekhal.Miller.Navigator qualified as Navigator
import Hekhal.Terminal.Widget (Identity (..))
import Hekhal.Text (Flow (..), textWidget)
import Hekhal.Window (Window)
import Replumb.Entry (Entry (..), entriesIn, isHidden, label)

-- | The columns around the directory that the cursor is in, and the working directory.
data Chdir = Chdir {working :: FilePath, showHidden :: Bool, navigator :: Navigator FilePath}

-- | What a key does to the columns: keep them, close them, or keep them and say why something failed.
data Choice = Stay Chdir | Close | Failed Chdir Text

sourceOf :: Bool -> FilePath -> Source IO FilePath
sourceOf showHidden keeping =
    Source
        { parent = \path -> let above = takeDirectory path in if above == path then Nothing else Just above
        , title = \path -> if takeFileName path == "" then "/" else Text.pack (takeFileName path)
        , children = \path -> do
            entries <- either (const []) id <$> try @IOException (entriesIn path)
            pure [Item (path </> entry.path) (Name (Text.pack (path </> entry.path))) (textWidget (Listed [entry.kind]) False (label entry)) entry.directory | entry <- entries, showHidden || not (isHidden entry.path) || (path </> entry.path </> "") `isPrefixOf` (keeping </> "")]
        , text = \path -> Just . either (Text.pack . show) id <$> try @IOException (contentsOf path)
        , flow = Wrapped
        }

contentsOf :: FilePath -> IO Text
contentsOf path = do
    regular <- isRegularFile <$> getFileStatus path
    if not regular
        then pure Message.specialFile
        else do
            bytes <- withBinaryFile path ReadMode (`ByteString.hGet` 65536)
            size <- getFileSize path
            pure (if ByteString.elem 0 bytes then Message.binaryFile size else decodeUtf8Lenient bytes)

-- | The columns around a directory on a screen of the size, which is the working directory. A hidden entry is listed even when hidden entries are off if it is on the way to the directory the cursor is in, so that the cursor of the column that holds it can be on it.
open :: Int -> Int -> FilePath -> IO Chdir
open width height directory = Chdir directory False <$> Navigator.open (sourceOf False directory) width height directory Nothing

-- | The columns, one for the parent if the cursor has been in it, the directory's and what is selected.
columns :: Chdir -> [Column]
columns chdir = Navigator.columns chdir.navigator

-- | The index of the column that the cursor is in.
focusedColumn :: Chdir -> Int
focusedColumn chdir = Navigator.focusedColumn chdir.navigator

-- | The working directory, which only Enter on a directory changes.
workingDirectoryOf :: Chdir -> FilePath
workingDirectoryOf chdir = chdir.working

-- | The window that the cursor is in.
activeWindow :: Chdir -> Window
activeWindow chdir = Navigator.activeWindow chdir.navigator

-- | What a key does, on a screen of the size: moves in the columns, shows or hides hidden entries, makes the directory selected the working one, or closes the columns.
press :: Int -> Int -> Key -> [Modifier] -> Chdir -> IO Choice
press width height key modifiers chdir = case (key, modifiers) of
    (KChar '.', []) | not (Navigator.typing chdir.navigator) -> do
        moved <- Navigator.refresh (sourceOf (not chdir.showHidden) chdir.navigator.directory) width height chdir.navigator
        pure (Stay chdir{showHidden = not chdir.showHidden, navigator = moved})
    _ ->
        Navigator.press (sourceOf chdir.showHidden chdir.navigator.directory) width height key modifiers chdir.navigator >>= \case
            Navigator.Stay moved -> pure (Stay chdir{navigator = moved})
            Navigator.Close -> pure Close
            Navigator.Chose moved item
                | item.expandable ->
                    try @IOException (listDirectory item.node) >>= \case
                        Right _ -> pure (Stay chdir{working = item.node, navigator = moved})
                        Left failure -> pure (Failed chdir{navigator = moved} (Text.pack (show failure)))
                | otherwise -> pure (Stay chdir{navigator = moved})
