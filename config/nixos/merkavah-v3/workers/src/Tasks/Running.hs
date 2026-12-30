-- | Has the tasks on the message board done, and writes there what comes of them.
module Tasks.Running (Workers (..), running) where

import Control.Concurrent.Async (Async, async, cancel, poll, race, race_)
import Control.Exception (IOException, bracket, displayException, try)
import Control.Monad (filterM, forever, void, when)
import Data.Foldable (for_, traverse_)
import Data.IORef
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time (NominalDiffTime, addUTCTime, getCurrentTime)
import Kushim (Entry (..), Event (..), Ledger, Ref)
import Kushim qualified
import Merkavah.Agent (appendAfter, awaitOn)
import Merkavah.Moment (Moment, now, sleep)
import Silence (Silence (..))
import System.IO (hPutStrLn, stderr)
import Tasks
import Worker (Outcome (..))

-- | How the worker of a task is told something, which it takes in even while it runs, how it is run until it has nothing left to do, how it is stopped, whether it is silent or held back, and who hears its report. One that is run again goes on where it was, or says its last words again.
data Workers = Workers {tell :: Task -> Text -> IO (), run :: Task -> IO Outcome, end :: Task -> IO (), silent :: Task -> IO (Maybe Silence), post :: Task -> Text -> IO ()}

-- | Goes on with the tasks that were begun, whose workers are told at once what is new, and begins the oldest that waits for no other if there is a place for one more worker: one at a time, this long after the last, so that its use of the accounts is seen before the next.
running :: NominalDiffTime -> Workers -> IO Int -> Ledger -> IO ()
running pause workers places shared = bracket (newIORef mempty) (\atWork -> readIORef atWork >>= traverse_ cancel) \atWork -> do
    begunLast <- newIORef Nothing
    -- a worker goes on while this doesn't run, and its task may have been dropped then
    (_, before) <- current
    traverse_ workers.end (filter (\it -> it.standing == Dropped && not (isNew it)) before)
    forever do
        (end', all') <- current
        readIORef atWork >>= filterMap (fmap isNothing . poll) >>= writeIORef atWork
        traverse_ (attend atWork) all'
        time <- getCurrentTime
        rested <- maybe True ((<= time) . addUTCTime pause) <$> readIORef begunLast
        count <- if rested then places else pure 0
        when (length (filter ((== Begun) . (.standing)) all') < count) do
            for_ (find (\it -> it.standing == Waiting && isNew it && null (hindering all' it)) all') \it -> do
                writeIORef begunLast (Just time)
                begin it
        race_ (sleep pause) (Kushim.transact shared (Kushim.lookup board >>= \now' -> when (now' == Just end') Kushim.retry))
  where
    attend :: IORef (Map Ref (Async ())) -> Task -> IO ()
    attend atWork it = do
        isAtWork <- Map.member it.ref <$> readIORef atWork
        case it.standing of
            Waiting | not (isNew it) -> begin it
            Begun | isAtWork -> listen it
            Begun -> async (work it) >>= modifyIORef' atWork . Map.insert it.ref
            _ -> pure ()
    -- it is told first: one that is told twice does less harm than one that is never told
    begin it = do
        for_ it.untold \entry -> workers.tell it entry.event.text
        void (write it (said "begun" ""))
    -- a silence is known by when it began, so that each is told of once
    listen it =
        workers.silent it >>= \case
            Just silence | silentSince it /= Just silence.since -> void (write it (silentOf (case silence of Silence{} -> "silent"; Held{} -> "held") silence.since silence.awaited))
            Nothing | isJust it.silent -> void (write it (said "resumed" ""))
            _ -> pure ()
    work it = do
        outcome <- try (race (ending it) (workers.run it))
        (_, there) <- standingNow it
        case there of
            Just same
                | same.standing == Begun, same.latest.ref /= it.latest.ref -> work same
                | same.standing == Begun -> either stopped (finished same . either id id) outcome
            _ -> pure ()
    -- posted only once it's on the board, as a worker that is run again says its last words again
    finished it outcome = do
        written <- write it (told outcome)
        case outcome of
            Said report | written -> workers.post it report
            _ -> pure ()
    stopped why = hPutStrLn stderr ("a worker stopped: " <> displayException @IOException why) >> sleep pause
    -- one that is just being started can't be ended yet, so it is ended until it has
    ending it = do
        _ <- awaitOn shared board (find (\same -> same.ref == it.ref && same.standing == Dropped) . tasksIn <$> Kushim.query mempty)
        forever (workers.end it >> sleep 1)
    told = \case
        Said text -> said "done" text
        Asked text -> said "asked" text
    said kind text it at = saidOf kind it "" at text
    -- unless something else was said of it since; whether it was
    write :: Task -> (Task -> Moment -> Event) -> IO Bool
    write it event = do
        at <- now
        (end, there) <- standingNow it
        if fmap (.latest.ref) there == Just it.latest.ref
            then do
                written <- appendAfter shared board end (void (Kushim.extend board (event it at)))
                if written then pure True else write it event
            else pure False
    standingNow it = fmap (find ((== it.ref) . (.ref))) <$> current
    current = Kushim.transact shared do
        end <- Kushim.lookup board >>= maybe Kushim.retry pure
        Kushim.at end
        (end,) . tasksIn <$> Kushim.query mempty
    filterMap keep entries = Map.fromList <$> filterM (keep . snd) (Map.toList entries)
