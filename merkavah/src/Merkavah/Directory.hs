-- | What the files of a directory say of working in it, such as AGENTS.md and README.md: those of where the agent starts are a part of the prompt, and those of another directory are shown when it goes there.
--
-- > here <- Directory.reading ["AGENTS.md", "CLAUDE.md"]
-- > conversation … [("directory", here), …] …
-- > … <> Directory.entering ["AGENTS.md", "CLAUDE.md"] branch
--
-- Meant to be imported qualified, as @Directory@.
module Merkavah.Directory (reading, entering) where

import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Kushim (Mark, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Moment (now)
import Merkavah.Replumb.Kept (changeIn, changing)
import Replumb.Client (Change (..), Place (..))
import System.Directory (canonicalizePath, doesFileExist, doesPathExist, getCurrentDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (catchIOError)

data File = File {path :: FilePath, text :: Text}

-- | The files of these names in the directory that the program runs in and in those above it, up to the root of its repository, outermost first.
reading :: [FilePath] -> IO Text
reading names = said <$> (getCurrentDirectory >>= around >>= filesOf names)

-- | Shows the agent the files of these names in each directory that its session goes to, and in those above it, once.
entering :: [FilePath] -> Mark -> Agent
entering names branch = Agent \ledger -> do
    begun <- getCurrentDirectory >>= around >>= filesOf names
    let show' entry = case changeIn entry >>= (.place) >>= (.directory) of
            Nothing -> pure (pure ())
            Just directory -> do
                there <- around directory >>= filesOf names
                at <- now
                before <- mapMaybe (known "path") <$> onBranch ledger branch (Kushim.query (ofKind "file"))
                let files = filter ((`notElem` map (.path) begun <> map Text.unpack before) . (.path)) there
                pure (traverse_ (\file -> Kushim.extend branch (newEvent "file" (("path", Text.pack file.path) : timed at) (Text.stripEnd file.text))) files)
        Agent start = follow "directory" changing show' branch
    start ledger

-- | The files as the model reads them.
said :: [File] -> Text
said files = Text.intercalate "\n\n" ["<file path=\"" <> Text.pack file.path <> "\">\n" <> Text.stripEnd file.text <> "\n</file>" | file <- files]

-- | The directory and those above it up to the root of its repository, outermost first. One that is in no repository is alone.
around :: FilePath -> IO [FilePath]
around directory = canonicalizePath directory >>= \start -> maybe [start] reverse <$> upwards start
  where
    upwards here = do
        isRoot <- doesPathExist (here </> ".git")
        let above = takeDirectory here
        if
            | isRoot -> pure (Just [here])
            | above == here -> pure Nothing
            | otherwise -> fmap (here :) <$> upwards above

-- | Those there are, each once, as one of them is often a link to another.
filesOf :: [FilePath] -> [FilePath] -> IO [File]
filesOf names directories = do
    paths <- nub <$> (traverse canonicalizePath =<< filterM' [directory </> name | directory <- directories, name <- names])
    concat <$> traverse (\path -> ((\bytes -> [File path (decodeUtf8Lenient bytes)]) <$> ByteString.readFile path) `catchIOError` \_ -> pure []) paths
  where
    filterM' = fmap concat . traverse (\path -> (\there -> [path | there]) <$> doesFileExist path)
