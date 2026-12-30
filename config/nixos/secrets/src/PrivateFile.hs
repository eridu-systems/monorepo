-- | Files that nobody but their user reads.
module PrivateFile (replaceFile) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import System.Directory (renameFile)
import System.IO (hClose, hFlush)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), defaultFileFlags, fdToHandle, openFd)
import System.Posix.Unistd (fileSynchronise)

-- | Whole or not at all, also when the power goes.
replaceFile :: FilePath -> ByteString -> IO ()
replaceFile path content = do
    file <- openFd new WriteOnly defaultFileFlags{creat = Just 0o600, trunc = True, cloexec = True}
    handle <- fdToHandle file
    ByteString.hPut handle content
    hFlush handle
    fileSynchronise file
    hClose handle
    renameFile new path
  where
    new = path <> ".new"
