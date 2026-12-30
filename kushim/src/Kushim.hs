-- | A ledger: events that are only ever added, in one SQLite file that any number of processes read and write.
--
-- Whoever can open a ledger can do everything in it. An event can follow another event, so a ledger is a forest, and a branch is a `Mark` on its last event, which `extend` moves. Everything is read and written in a `Transaction`, and `follow` gives the events of a branch as they are appended.
--
-- Meant to be imported qualified, as @Kushim@.
--
-- > said text = Event{kind = "said", header = mempty, body = Text text}
-- >
-- > Kushim.withLedger "ledger.db" \ledger -> do
-- >     question <- Kushim.transact ledger (Kushim.extend "main" (said "Who counts the barley?"))
-- >     _ <- Kushim.transact ledger (Kushim.extend "main" (said "Kushim."){header = Map.singleton "answers" (Kushim.written question)})
-- >     Kushim.transact ledger (Kushim.query (Kushim.links "answers" question))
module Kushim (
    Ledger,
    withLedger,
    transact,
    Transaction,
    Mode (..),
    append,
    extend,
    include,
    mark,
    lookup,
    marks,
    get,
    query,
    at,
    retry,
    follow,
    followAfter,
    module Kushim.Event,
    module Kushim.Where,
) where

import Control.Monad (when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Kushim.Event
import Kushim.Internal.Changes qualified as Changes
import Kushim.Internal.Database qualified as Database
import Kushim.Internal.Execution (attempt)
import Kushim.Internal.Transaction
import Kushim.Stream (Source (..), Stream (..), withStream)
import Kushim.Where
import System.Directory (makeAbsolute)
import Prelude hiding (lookup)

-- | Opens the ledger in the file, makes the file if there is none, and closes it when the action ends. The file is on a local disk: another machine or user reaches the ledger through "Kushim.Remote".
withLedger :: FilePath -> (Ledger -> IO a) -> IO a
withLedger file action = do
    path <- makeAbsolute file
    Database.opening path \connections -> Changes.watching path \changes ->
        action $ Ledger \access transaction ->
            let run begin = do
                    seen <- Changes.count changes
                    Database.withConnection connections access (attempt begin (Changes.announce path) transaction) >>= \case
                        Right value -> pure value
                        Left Overtaken -> run case access of
                            Reading -> "BEGIN"
                            Writing -> "BEGIN IMMEDIATE"
                        Left Waiting -> Changes.awaitAfter changes seen >> run "BEGIN"
             in run "BEGIN"

-- | Runs the transaction, which commits when it ends and leaves nothing behind when it throws.
--
-- It starts as a reader, which waits for nobody, and becomes the one writer at its first `append` or `mark`. If another writer has been there since it started, it runs again from the start, as the writer all along; that is safe because a `Transaction` can't do IO.
transact :: Ledger -> Transaction mode a -> IO a
transact (Ledger run) = run Writing

-- | The events of a branch that a reader hasn't handled, oldest first, and then each that is appended: @follow ledger branch reader condition@.
--
-- The reader's own mark says how far it has come, and `follow` starts after it, or at the branch's first event if there is no such mark. Nothing else moves the mark: the reader does, in the transaction that appends what it makes of the event, so that a crash neither skips an event nor answers one twice.
--
-- > import Kushim.Stream (Stream (..), withStream)
-- >
-- > withStream (follow ledger "main" "answerer" mempty) \stream -> forever do
-- >     Just entry <- stream.next
-- >     answer <- …
-- >     transact ledger (extend "main" answer >> mark "answerer" entry.ref)
follow :: Ledger -> Mark -> Mark -> Where -> Source Entry
follow ledger branch reader condition = Source \consume -> do
    start <- transact ledger (lookup reader)
    withStream (followAfter ledger branch start condition) consume

-- | `follow` for a reader that keeps for itself how far it has come, as one that may only read the ledger does: from after the event, or from the branch's first.
followAfter :: Ledger -> Mark -> Maybe Ref -> Where -> Source Entry
followAfter ledger branch start condition = Source \consume -> do
    position <- newIORef (start, [])
    let next =
            readIORef position >>= \case
                (_, entry : later) -> Just entry <$ writeIORef position (Just entry.ref, later)
                (handled, []) -> transact ledger (batchAfter handled) >>= writeIORef position >> next
    consume Stream{next}
  where
    -- The next events, a batch at a time since finding where to go on costs more than an event. If there are none that meet the condition, the branch's end is where to go on, so that those that don't are read once.
    batchAfter handled = do
        end <- lookup branch >>= maybe retry pure
        -- Most of what wakes a reader is on other branches.
        when (Just end == handled) retry
        between handled end
        query (oldest 100 condition) >>= \case
            [] ->
                query (oldest 1 mempty) >>= \case
                    [] -> retry
                    _ -> pure (Just end, [])
            entries -> pure (handled, entries)
