-- | Learning that a ledger was written to, by any process.
module Kushim.Internal.Changes (Changes, watching, count, awaitAfter, announce) where

import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (bracket)
import Control.Monad (forever)
import System.Linux.Inotify qualified as Inotify
import System.Posix.Files (touchFile)

-- | How many times the ledger's file was announced to have changed.
newtype Changes = Changes (TVar Int)

-- | Runs the action with the count of the file's changes.
--
-- What is watched is the file's times, which `announce` sets, and not writes to the log: SQLite writes a commit to the log before readers can see it, so a reader woken by the write could find nothing and wait on. A process that dies between its commit and `announce` closes the file, which counts too.
watching :: FilePath -> (Changes -> IO a) -> IO a
watching path action =
    bracket Inotify.init Inotify.close \inotify -> do
        _ <- Inotify.addWatch inotify path (Inotify.in_ATTRIB <> Inotify.in_CLOSE_WRITE)
        changes <- newTVarIO 0
        withAsync (forever (Inotify.getEvent inotify >> atomically (modifyTVar' changes (+ 1)))) \listener ->
            link listener >> action (Changes changes)

-- | The count now.
count :: Changes -> IO Int
count (Changes changes) = readTVarIO changes

-- | Blocks until the count is past the one given.
awaitAfter :: Changes -> Int -> IO ()
awaitAfter (Changes changes) seen = atomically (readTVar changes >>= check . (> seen))

-- | Tells every process that watches the file that a commit was made.
announce :: FilePath -> IO ()
announce = touchFile
