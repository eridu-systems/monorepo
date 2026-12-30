-- | The two ends of a remote ledger. The steps of a transaction are performed where the ledger is, and what comes between them runs at the client, so the serving end runs a transaction of its own whose steps are the client's requests.
module Kushim.Internal.Remote (serveLedger, serveLedgerWithin, withRemoteLedger, withRemoteLedgerWithin) where

import Codec.Serialise (Serialise, serialise)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (atomically, check, newEmptyTMVarIO, newTVarIO, orElse, putTMVar, readTVar, readTVarIO, registerDelay, takeTMVar, throwSTM, writeTVar)
import Control.Exception (Exception (..), IOException, SomeException, bracket, mask, throwIO, try, tryJust)
import Control.Monad (forever, void, when)
import Control.Monad.Trans.Reader (ReaderT (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Database.SQLite.Simple (FormatError, ResultError, SQLError)
import Facetious (Connection, ConnectionFailure (..), close)
import Kushim.Event (LedgerError (..))
import Kushim.Internal.Protocol (Message (..), Reply (..), Request (..), hear, read, tell, writes)
import Kushim.Internal.Transaction (Access (..), Ledger (..), Steps (..), Transaction (..), Undone (..))
import System.Timeout (timeout)
import Prelude hiding (read)

-- | Serves the ledger to the client at the other end, until it closes the connection: one transaction at a time, with what this access allows of it. What a transaction did is undone at once if the connection is cut.
--
-- A transaction can't hold the ledger for long: it is undone, and `Kushim.transact` throws `LeaseExpired` at the client, once a step of it takes ten seconds, the client is silent for ten between two, or it isn't over ten seconds after it first wrote. One that waits in `Kushim.retry` holds nothing and can wait for as long as it likes.
serveLedger :: Access -> Ledger -> Connection -> IO ()
serveLedger = serveLedgerWithin defaultLease

defaultLease :: NominalDiffTime
defaultLease = 10

-- | `serveLedger` with this lease. While a request waits for its reply, the client hears twice in each lease that the service is alive.
serveLedgerWithin :: NominalDiffTime -> Access -> Ledger -> Connection -> IO ()
serveLedgerWithin lease access (Ledger run) connection = do
    arrived <- newEmptyTMVarIO
    owing <- newTVarIO False
    let receiving = hear connection >>= mapM_ \request -> atomically (putTMVar arrived request >> writeTVar owing True) >> receiving
        reply message = atomically (writeTVar owing False) >> tell connection (Replied message)
        -- It runs as long as the connection, since stopping it in the middle of a send would cut that.
        reassuring = forever do
            threadDelay (microseconds (lease / 2))
            waiting <- readTVarIO owing
            when waiting (tell connection Alive)
        next = atomically (takeTMVar arrived)
        nextInTime = do
            expired <- registerDelay (microseconds lease)
            atomically (takeTMVar arrived `orElse` (readTVar expired >>= check >> throwSTM LeaseExpired))
    race_ receiving . race_ reassuring $ forever do
        turn <- next >>= newIORef . Arrived
        outcome <- tryJust ledgerError (run access (requested lease access nextInTime reply turn))
        readIORef turn >>= \case
            Answered -> void next
            _ -> pure ()
        reply (either Failed (Answer . serialise) outcome)

-- | Throws the exception if the action takes longer.
within :: (Exception late) => late -> NominalDiffTime -> IO a -> IO a
within late limit action = timeout (microseconds limit) action >>= maybe (throwIO late) pure

microseconds :: NominalDiffTime -> Int
microseconds = ceiling . (* 1_000_000)

-- | Where the client's latest request is. Each gets one reply.
data Turn
    = Arrived Request
    | -- | It is being performed. A run of the transaction that starts here comes after one that was undone.
      Performing
    | Answered

-- | The transaction whose steps are the requests, up to the one to commit, which is left to be answered once it has.
requested :: NominalDiffTime -> Access -> IO Request -> (Reply -> IO ()) -> IORef Turn -> Transaction mode ()
requested lease access nextInTime reply turn = Transaction $ ReaderT \steps ->
    readIORef turn >>= \case
        -- It may have the writers' lock from its start this time.
        Performing -> holding (perform True steps)
        _ -> perform False steps
  where
    -- What keeps other writers waiting is over within one lease, however many steps it has.
    holding = within LeaseExpired lease
    perform held steps =
        request >>= \case
            Append parent event -> writing (steps.append parent event)
            Include entry -> writing (steps.include entry)
            MoveMark name ref -> writing (steps.mark name ref)
            Lookup name -> answer (steps.lookup name)
            Marks -> answer steps.marks
            Get ref -> answer (steps.get ref)
            Query condition -> answer (steps.query condition)
            Look sight -> answer (steps.look sight)
            Commit -> pure ()
            Wait -> throwIO Waiting
      where
        writing :: (Serialise answer) => IO answer -> IO ()
        writing = case access of
            Reading -> const (throwIO ReadOnly)
            Writing | held -> answer
            Writing -> \action -> holding (reply' action >> perform True steps)
        answer :: (Serialise answer) => IO answer -> IO ()
        answer action = reply' action >> perform held steps
    reply' :: (Serialise answer) => IO answer -> IO ()
    reply' action = within LeaseExpired lease action >>= respond . Answer . serialise
    request =
        readIORef turn >>= \case
            Arrived first -> first <$ writeIORef turn Performing
            Performing -> respond RunAgain >> request
            Answered -> nextInTime >>= \following -> following <$ writeIORef turn Performing
    respond message = within LeaseExpired lease (reply message) >> writeIORef turn Answered

-- | What the client is told of a failure. One that is neither the ledger's nor of the client's SQL ends the connection.
ledgerError :: SomeException -> Maybe LedgerError
ledgerError failure
    | Just own <- fromException failure = Just own
    | Just refused <- fromException failure = saying (refused :: SQLError)
    | Just misbound <- fromException failure = saying (misbound :: FormatError)
    | Just misread <- fromException failure = saying (misread :: ResultError)
    | otherwise = Nothing
  where
    saying :: (Exception failure) => failure -> Maybe LedgerError
    saying = Just . Remote . Text.pack . displayException

-- | Runs the action with the ledger that `serveLedger` serves at the other end of the connections that the first argument makes, which are closed when the action ends.
--
-- > withRemoteLedger (dial >>= connect keys (== "the service's identity")) \ledger -> transact ledger …
--
-- There is a connection for each transaction that runs at the same time, and one that is free is used again. `Kushim.transact` throws facetious's `ConnectionFailure` if the connection fails, which undoes the transaction unless it was committing: then it may have committed. One that wasn't is tried again once before that. It throws `Cut` too when connecting, sending a request or hearing from the service takes twenty seconds, as when the service's machine is gone.
--
-- A service that was reached once may be away for as long, as when it restarts: a transaction that is about to begin waits for it, and one that waits in `Kushim.retry`, as `Kushim.follow` does, goes on when it is back.
withRemoteLedger :: IO Connection -> (Ledger -> IO a) -> IO a
withRemoteLedger = withRemoteLedgerWithin defaultLease

-- | `withRemoteLedger` for a service with this lease. The client gives up on it after two leases of silence: a reply that takes a whole lease to send still arrives in time.
withRemoteLedgerWithin :: NominalDiffTime -> IO Connection -> (Ledger -> IO a) -> IO a
withRemoteLedgerWithin lease connect action = do
    reached <- newIORef False
    let patience = 2 * lease
        reaching = within Cut patience connect <* writeIORef reached True
        again =
            try reaching >>= \case
                Right connection -> pure connection
                Left failure -> do
                    before <- readIORef reached
                    if before && away failure then threadDelay (microseconds (patience / 100)) >> again else throwIO failure
        away failure = fromException failure == Just Cut || isJust (fromException @IOException failure)
    bracket (newIORef []) (\idle -> atomicModifyIORef' idle ([],) >>= mapM_ close) \idle -> action (Ledger \_ transaction -> overConnection patience (within Cut patience again) idle True transaction)

-- | Runs the transaction over a connection that was idle, or a new one if there is none. The service is gone if it is silent for this long.
--
-- One that is cut before it could commit anything runs again over another connection: any number of times if it was resting, before the first reply over a connection that was idle or in a wait, and else once if the last argument says so, since it may be what brings the service down.
overConnection :: NominalDiffTime -> IO Connection -> IORef [Connection] -> Bool -> Transaction mode a -> IO a
overConnection patience connect idle spare transaction = attempt >>= either (\left -> overConnection patience connect idle left transaction) pure
  where
    attempt = mask \restore -> do
        (connection, kept) <- atomicModifyIORef' idle (\case free : others -> (others, Just free); [] -> ([], Nothing)) >>= maybe ((,False) <$> connect) (pure . (,True))
        resting <- newIORef kept
        wrote <- newIORef False
        committing <- newIORef False
        let exchange request = do
                case request of
                    Wait -> writeIORef resting True >> writeIORef wrote False
                    Commit -> readIORef wrote >>= writeIORef committing
                    _ | writes request -> writeIORef wrote True
                    _ -> pure ()
                inTime (tell connection request)
                replied <* writeIORef resting False
            replied =
                inTime (hear connection) >>= \case
                    Just (Replied reply) -> pure reply
                    Just Alive -> replied
                    Nothing -> throwIO Cut
        try (restore (interactively exchange transaction)) >>= \case
            Right value -> Right value <$ atomicModifyIORef' idle (\others -> (connection : others, ()))
            Left failure -> do
                void (timeout (microseconds patience) (close connection))
                rested <- readIORef resting
                unsure <- readIORef committing
                if
                    | fromException failure /= Just Cut -> throwIO (failure :: SomeException)
                    | rested -> pure (Left spare)
                    | spare && not unsure -> pure (Left False)
                    | otherwise -> throwIO failure
    inTime :: IO b -> IO b
    inTime = within Cut patience

-- | Runs the transaction, each of its steps an exchange, until it commits.
interactively :: (Request -> IO Reply) -> Transaction mode a -> IO a
interactively exchange (Transaction transaction) = run
  where
    run =
        try (runReaderT transaction steps <* ask @() Commit) >>= \case
            Right value -> pure value
            Left Overtaken -> run
            Left Waiting -> try @Undone (ask @() Wait) >> run
    steps =
        Steps
            { append = \parent event -> ask (Append parent event)
            , include = ask . Include
            , mark = \name ref -> ask (MoveMark name ref)
            , lookup = ask . Lookup
            , marks = ask Marks
            , get = ask . Get
            , query = ask . Query
            , look = ask . Look
            }
    ask :: (Serialise answer) => Request -> IO answer
    ask request =
        exchange request >>= \case
            Answer bytes -> read bytes
            RunAgain -> throwIO Overtaken
            Failed failure -> throwIO failure
