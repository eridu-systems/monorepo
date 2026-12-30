{-# LANGUAGE Trustworthy #-}

-- | What a path is and how paths are listed: the one presentation that @ls@, glob results, tab completion of paths and a host's file browser share. Directories come first, then by the code points of their names, hidden names (a dot first) left out where a listing is asked to leave them out, and each path's @ls -F@ indicator.
module Replumb.Entry (
    Entry (..),
    Kind (..),
    entryOf,
    entriesIn,
    ordered,
    isHidden,
    indicator,
    label,
) where

import Data.Bits ((.&.))
import Data.List (sortOn)
import Replumb.Internal.Directory qualified as Directory
import Replumb.Wire (Entry (..), Kind (..), indicator, label)
import System.FilePath (takeFileName, (</>))
import System.IO.Error qualified as IO.Error
import System.Posix.Files qualified as Posix

-- | The entry for a path, relative to the statement's directory: what it is, without following a link, and whether it is a directory, which a link may be to; a path that can't be read is a regular file.
entryOf :: FilePath -> IO Entry
entryOf path = do
    status <- IO.Error.tryIOError (Directory.getSymbolicLinkStatus path)
    case status of
        Left _ -> pure (Entry path Regular False)
        Right found
            | Posix.isSymbolicLink found -> either (const (Entry path Orphan False)) (Entry path Symlink . Posix.isDirectory) <$> IO.Error.tryIOError (Directory.getFileStatus path)
            | Posix.isDirectory found -> pure (Entry path Directory True)
            | Posix.isSocket found -> pure (Entry path Socket False)
            | Posix.isNamedPipe found -> pure (Entry path Pipe False)
            | Posix.isBlockDevice found || Posix.isCharacterDevice found -> pure (Entry path Device False)
            | Posix.isRegularFile found && Posix.fileMode found .&. 0o111 /= 0 -> pure (Entry path Executable False)
            | otherwise -> pure (Entry path Regular False)

-- | The entries of a directory, hidden ones included, each by its name, in the order of 'ordered'; the directory can't be read: an 'IOError'.
entriesIn :: FilePath -> IO [Entry]
entriesIn directory = do
    names <- Directory.listDirectory directory
    ordered <$> traverse (\name -> (\entry -> entry{path = name}) <$> entryOf (directory </> name)) names

-- | Directories (and links to them) first, then everything else, each group by the code points of the paths.
ordered :: [Entry] -> [Entry]
ordered = sortOn (\entry -> (not entry.directory, entry.path))

-- | Whether the last component of the path starts with a dot.
isHidden :: FilePath -> Bool
isHidden path = take 1 (takeFileName path) == "."
