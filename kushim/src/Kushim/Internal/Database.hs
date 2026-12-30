-- | A ledger's file: its tables, and the connections to it.
module Kushim.Internal.Database (Connections, opening, withConnection, busy, inPlaceOfBytes) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, swapMVar)
import Control.Exception (bracket, onException, throwIO, tryJust)
import Control.Monad (forM_, guard, when)
import Data.IORef (newIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Only (..), close, execute_, open, query_, withImmediateTransaction)
import Database.SQLite.Simple qualified as SQLite
import Database.SQLite.Simple.Internal (Connection (..))
import Database.SQLite3 qualified as Direct
import Kushim.Event (LedgerError (..))
import Kushim.Internal.Transaction (Access (..))

-- | The connections to one file that nothing is using now, by what they are for.
data Connections = Connections
    { path :: FilePath
    , reading :: MVar [Connection]
    , writing :: MVar [Connection]
    }

-- | Runs the action with the connections to the file, which is made if it isn't there, and closes them when it ends.
opening :: FilePath -> (Connections -> IO a) -> IO a
opening path = bracket start \connections -> forM_ [connections.reading, connections.writing] \idle -> swapMVar idle [] >>= mapM_ close
  where
    start = do
        connection <- connect path Writing
        prepare connection `onException` close connection
        Connections path <$> newMVar [] <*> newMVar [connection]

-- | Runs the action with a connection that nothing else uses meanwhile. One for `Reading` can't write, whatever SQL it is given.
withConnection :: Connections -> Access -> (Connection -> IO a) -> IO a
withConnection connections access = bracket acquire \connection -> modifyMVar_ idle (pure . (connection :))
  where
    idle = case access of
        Reading -> connections.reading
        Writing -> connections.writing
    acquire =
        modifyMVar idle \case
            connection : others -> pure (others, connection)
            [] -> ([],) <$> connect connections.path access

connect :: FilePath -> Access -> IO Connection
connect path access = do
    connection <- case access of
        Reading -> Connection <$> Direct.open2 (Text.pack path) [Direct.SQLOpenReadOnly] Direct.SQLVFSDefault <*> newIORef 0
        Writing -> open path
    flip onException (close connection) do
        -- Milliseconds that a statement waits for another's lock before it fails as busy, which nothing can interrupt. Whoever is busy tries again.
        execute_ connection "PRAGMA busy_timeout = 1000"
        execute_ connection "PRAGMA foreign_keys = ON"
        -- A commit waits until it is on the disk, so that a power loss takes none.
        execute_ connection "PRAGMA synchronous = FULL"
        _ <- query_ connection "PRAGMA journal_size_limit = 67108864" :: IO [Only Int]
        pure connection

-- | Puts the file in WAL mode, in which readers and a writer don't wait for each other, and makes its tables.
prepare :: Connection -> IO ()
prepare connection =
    busy attempt >>= \case
        Just () -> pure ()
        Nothing -> prepare connection
  where
    attempt = do
        _ <- query_ connection "PRAGMA journal_mode = WAL" :: IO [Only Text]
        withImmediateTransaction connection do
            version <- query_ connection "PRAGMA user_version"
            forM_ version \(Only number) -> do
                when (number `notElem` [0, 4]) (throwIO (OtherSchema number))
                when (number == 0) do
                    mapM_ (execute_ connection) tables
                    execute_ connection "PRAGMA user_version = 4"
                execute_ connection bytesTable

-- | The tables.
--
-- An event's @chain@ is the position of the first event of its run: an event goes on its parent's chain, unless another already followed that parent, and then it starts one. The past of an event is then a stretch of each of a few chains, however long the ledger is.
--
-- @missing@ is the ref of a parent that the ledger didn't have when the event was included.
tables :: [SQLite.Query]
tables =
    [ "CREATE TABLE kushim_events (position INTEGER PRIMARY KEY, ref TEXT NOT NULL UNIQUE, parent INTEGER REFERENCES kushim_events, missing TEXT, chain INTEGER NOT NULL, kind TEXT NOT NULL, header TEXT NOT NULL, body TEXT NOT NULL) STRICT"
    , "CREATE INDEX kushim_events_chain ON kushim_events (chain)"
    , "CREATE INDEX kushim_events_chain_kind ON kushim_events (chain, kind)"
    , "CREATE INDEX kushim_events_kind ON kushim_events (kind)"
    , "CREATE TABLE kushim_links (target TEXT NOT NULL, field TEXT NOT NULL, source INTEGER NOT NULL REFERENCES kushim_events, PRIMARY KEY (target, field, source)) STRICT, WITHOUT ROWID"
    , "CREATE TABLE kushim_marks (name TEXT PRIMARY KEY, position INTEGER NOT NULL REFERENCES kushim_events) STRICT, WITHOUT ROWID"
    ]

-- | The bodies that are bytes, whose events have 'inPlaceOfBytes' in their row. The table is no version of its own, since a program that doesn't know it can use the ledger all the same.
bytesTable :: SQLite.Query
bytesTable = "CREATE TABLE IF NOT EXISTS kushim_bytes (position INTEGER PRIMARY KEY REFERENCES kushim_events, bytes BLOB NOT NULL) STRICT"

-- | The body of such an event to a program that doesn't know of bytes. It is no Base64, which files are in there: an empty text would be an empty file to it, and it would keep in the ledger that it saw nothing in that.
inPlaceOfBytes :: Text
inPlaceOfBytes = "(bytes)"

-- | Runs the action, and gives `Nothing` if another connection's lock was in its way.
busy :: IO a -> IO (Maybe a)
busy action = either (const Nothing) Just <$> tryJust (\failure -> guard (SQLite.sqlError failure == SQLite.ErrorBusy)) action
