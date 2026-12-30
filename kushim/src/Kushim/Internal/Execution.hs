-- | How a transaction runs on a connection to the ledger's file.
module Kushim.Internal.Execution (attempt) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (cancel, poll, wait, withAsync)
import Control.Exception (SomeException, fromException, handle, mask, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Trans.Reader (ReaderT (..))
import Data.Aeson (decodeStrictText)
import Data.Aeson.Text (encodeToLazyText)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text.Lazy qualified as Lazy
import Database.SQLite.Simple (Connection, FromRow, Only (..), Query (..), ToRow, execute, execute_, totalChanges)
import Database.SQLite.Simple qualified as SQLite
import Database.SQLite.Simple.Internal (connectionHandle)
import Database.SQLite3 qualified as Direct
import Kushim.Event (Body (..), Entry (..), Event (..), LedgerError (..), Mark (..), Ref (..))
import Kushim.Internal.Database (inPlaceOfBytes)
import Kushim.Internal.Guard (guarded)
import Kushim.Internal.Payload (linksIn, refOf)
import Kushim.Internal.Transaction (Sight (..), Steps (..), Transaction (..), Undone (..))
import Kushim.Internal.Views (Scope (..), Sought (..), Span (..), select, spans)

-- | Runs the transaction once, begun with this statement. After a commit that wrote something, it runs the other action.
attempt :: Query -> IO () -> Transaction mode a -> Connection -> IO (Either Undone a)
attempt begin committed (Transaction transaction) connection = mask \restore -> do
    before <- totalChanges connection
    result <- try (restore (execute_ connection begin >> stepsOn connection >>= runReaderT transaction) <* execute_ connection "COMMIT")
    case result of
        Right value -> do
            after <- totalChanges connection
            when (after /= before) committed
            pure (Right value)
        Left failure -> do
            -- It fails if SQLite has rolled back already.
            void (try @SQLite.SQLError (execute_ connection "ROLLBACK"))
            if
                | Just undone <- fromException failure -> pure (Left undone)
                | Just SQLite.SQLError{sqlError = SQLite.ErrorBusy} <- fromException failure -> pure (Left Overtaken)
                | otherwise -> throwIO (failure :: SomeException)

stepsOn :: Connection -> IO Steps
stepsOn connection = do
    scope <- newIORef Everywhere
    let
        there ref = positionOf connection ref >>= maybe (throwIO (UnknownRef ref)) pure
        sought seen what = do
            let (sql, values) = select seen what
                -- The text of the whole query would say nothing to who wrote the condition.
                short failure = failure{SQLite.sqlErrorContext = "a query"} :: SQLite.SQLError
            map entryOf <$> handle (throwIO . short) (interruptible connection (guarded connection (SQLite.query connection (Query sql) values)))
        -- Adds the event, unless it is there already, and gives its row.
        add ref parent event =
            positionOf connection ref >>= \case
                Just position -> pure position
                Nothing -> do
                    let (text, bytes') = case event.body of
                            Text written -> (written, Nothing)
                            Bytes bytes -> (inPlaceOfBytes, Just bytes)
                    [Only position] <- SQLite.query_ connection "SELECT coalesce(max(position), 0) + 1 FROM kushim_events"
                    before <- maybe (pure Nothing) (positionOf connection) parent
                    chain <- maybe (pure position) (chainAfter connection position) before
                    execute connection "INSERT INTO kushim_events (position, ref, parent, missing, chain, kind, header, body) VALUES (?, ?, ?, ?, ?, ?, ?, ?)" (position, ref, before, if isNothing before then parent else Nothing, chain, event.kind, textOf event.header, text)
                    forM_ bytes' \bytes -> execute connection "INSERT INTO kushim_bytes (position, bytes) VALUES (?, ?)" (position, bytes)
                    forM_ (linksIn event) \(field, target) -> execute connection "INSERT INTO kushim_links (target, field, source) VALUES (?, ?, ?)" (target, field, position)
                    pure position
    pure
        Steps
            { append = \parent event -> do
                mapM_ there parent
                let ref = refOf parent event
                ref <$ add ref parent event
            , include = \Entry{ref, parent, event} -> do
                unless (refOf parent event == ref) (throwIO (Forged ref))
                void (add ref parent event)
            , mark = \name ref -> there ref >>= point connection name
            , lookup = marked connection
            , marks = Map.fromList <$> SQLite.query_ connection "SELECT marks.name, events.ref FROM kushim_marks AS marks JOIN kushim_events AS events ON events.position = marks.position"
            , get = \ref -> sought Everywhere (Named ref) >>= maybe (throwIO (UnknownRef ref)) pure . listToMaybe
            , query = \condition -> do
                seen <- readIORef scope
                sought seen (Meeting condition)
            , look = \(Between start end) -> do
                handled <- mapM there start
                upTo <- there end
                stretch <- SQLite.query_ connection (Query (spans upTo handled))
                writeIORef scope (Past [Span{chain, low, high} | (chain, low, high) <- stretch])
            }
  where
    entryOf (ref, parent, kind, header, text, bytes) = Entry{ref, parent, event = Event{kind, header = fromMaybe Map.empty (decodeStrictText header), body = maybe (Text text) Bytes bytes}}

textOf :: Map Text Text -> Text
textOf = Lazy.toStrict . encodeToLazyText

first :: (ToRow given, FromRow row) => Connection -> Query -> given -> IO (Maybe row)
first connection sql given = listToMaybe <$> SQLite.query connection sql given

-- | The chain of an event at the position whose parent is at the other: the parent's, if the parent is the last on it.
chainAfter :: Connection -> Int64 -> Int64 -> IO Int64
chainAfter connection position parent = do
    [(chain, end)] <- SQLite.query connection "SELECT chain, (SELECT max(position) FROM kushim_events WHERE chain = parent.chain) FROM kushim_events AS parent WHERE position = ?" (Only parent)
    pure if end == parent then chain else position

point :: Connection -> Mark -> Int64 -> IO ()
point connection name position =
    execute connection "INSERT INTO kushim_marks (name, position) VALUES (?, ?) ON CONFLICT (name) DO UPDATE SET position = excluded.position WHERE position <> excluded.position" (name, position)

marked :: Connection -> Mark -> IO (Maybe Ref)
marked connection name = fmap fromOnly <$> first connection "SELECT events.ref FROM kushim_marks AS marks JOIN kushim_events AS events ON events.position = marks.position WHERE marks.name = ?" (Only name)

positionOf :: Connection -> Ref -> IO (Maybe Int64)
positionOf connection ref = fmap fromOnly <$> first connection "SELECT position FROM kushim_events WHERE ref = ?" (Only ref)

-- | Runs a query that an exception stops, however long SQLite would take over it. The interrupt is repeated because one that comes just before the query starts does nothing.
interruptible :: Connection -> IO a -> IO a
interruptible connection action = withAsync action \running ->
    wait running `onException` uninterruptibleMask_ do
        _ <- forkIO (cancel running)
        let untilEnded = poll running >>= maybe (Direct.interrupt (connectionHandle connection) >> threadDelay 10_000 >> untilEnded) (const (pure ()))
        untilEnded
