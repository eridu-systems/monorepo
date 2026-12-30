-- | The sessions of this process, served to other processes.
module Replumb.Daemon (serveSessions) where

import Control.Concurrent.Async (race_, withAsync)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM (STM, TMVar, TQueue, TVar, atomically, check, modifyTVar', newEmptyTMVarIO, newTQueueIO, newTVarIO, orElse, putTMVar, readTQueue, readTVar, readTVarIO, registerDelay, retry, takeTMVar, writeTQueue, writeTVar)
import Control.Exception (bracket_, finally, throwIO, try)
import Control.Monad (forever, guard, unless, void)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time (NominalDiffTime)
import Facetious (Connection, ConnectionFailure, Identity, Listener, serve)
import Kushim.Stream (withStream)
import Kushim.Stream qualified as Stream
import Replumb.Client hiding (Result)
import Replumb.Interpreter (Interpreter)
import Replumb.Interpreter qualified as Interpreter
import Replumb.Protocol (Attached (..), SessionFailure (..), SessionName, Wanted (..), answering, hear, heard, tell)
import Replumb.Protocol qualified as Request

-- | A session, the clients that have it, and how many of its statements are running.
data Held = Held {session :: Session, clients :: TVar [Client], running :: TVar Int}

-- | What the client is still to be asked for, and whether it has gone.
data Client = Client {asked :: TQueue Question, gone :: TVar Bool}

data Question = Question Hash (TMVar (Maybe ByteString))

-- | Serves sessions to the identities that may do anything here. A session is ended once no client has had it, and nothing has run in it, for this long; and this returns once there has been no session, and no client, for as long.
serveSessions :: Interpreter -> NominalDiffTime -> (Identity -> IO Bool) -> Listener -> IO ()
serveSessions interpreter patience allowed listener = do
    sessions <- newTVarIO Map.empty
    conversations <- newTVarIO (0 :: Int)
    creating <- newMVar ()
    let conversing = bracket_ (atomically (modifyTVar' conversations (+ 1))) (atomically (modifyTVar' conversations (subtract 1)))
        -- One at a time, so that two clients of a name get the same.
        attached name home from watching =
            withMVar creating \() ->
                Map.lookup name <$> readTVarIO sessions >>= \case
                    Just held -> pure (held, Attached{running = True})
                    Nothing -> do
                        clients <- newTVarIO []
                        running <- newTVarIO 0
                        session <- Interpreter.start interpreter home (askAny clients) from
                        let held = Held{session, clients, running}
                        atomically (modifyTVar' sessions (Map.insert name held))
                        (held, Attached{running = False}) <$ watching name held
    withWatchers \watch ->
        race_ (lingers patience ((&&) <$> (Map.null <$> readTVar sessions) <*> ((== 0) <$> readTVar conversations))) $
            serve listener (fmap guard . allowed) \() connection -> conversing (converse sessions (\name home from -> attached name home from (\called held -> watch (ending sessions called held))) connection)
  where
    ending sessions name held = do
        lingers patience ((&&) <$> (null <$> readTVar held.clients) <*> ((== 0) <$> readTVar held.running))
        endSession sessions name held

-- | Returns once this has been so for as long.
lingers :: NominalDiffTime -> STM Bool -> IO ()
lingers patience idle = do
    atomically (idle >>= check)
    expired <- registerDelay (ceiling (patience * 1_000_000))
    still <- atomically ((True <$ (readTVar expired >>= check)) `orElse` (False <$ (idle >>= check . not)))
    unless still (lingers patience idle)

-- | Runs the action with what starts a thread that ends with it.
withWatchers :: ((IO () -> IO ()) -> IO a) -> IO a
withWatchers action = do
    queue <- newTQueueIO
    let following = atomically (readTQueue queue) >>= \watcher -> withAsync watcher (const following)
    withAsync following \_ -> action (atomically . writeTQueue queue)

type Sessions = TVar (Map SessionName Held)

endSession :: Sessions -> SessionName -> Held -> IO ()
endSession sessions name held = atomically (modifyTVar' sessions (Map.delete name)) >> held.session.end

-- | The value, from whoever has the session by then. If that is nobody, it waits for somebody.
askAny :: TVar [Client] -> Hash -> IO (Maybe ByteString)
askAny clients hash = do
    client <- atomically (readTVar clients >>= \case first : _ -> pure first; [] -> retry)
    answer <- newEmptyTMVarIO
    atomically (writeTQueue client.asked (Question hash answer))
    atomically ((Just <$> takeTMVar answer) `orElse` (Nothing <$ (readTVar client.gone >>= check))) >>= maybe (askAny clients hash) pure

converse :: Sessions -> (SessionName -> Request.Home -> Snapshot -> IO (Held, Attached)) -> Connection -> IO ()
converse sessions attached connection =
    heard connection >>= \case
        Request.Attach name home from -> do
            client <- Client <$> newTQueueIO <*> newTVarIO False
            given <- newTVarIO Nothing
            let leave = readTVar given >>= mapM_ \held -> writeTVar client.gone True >> modifyTVar' held.clients (filter ((/= client.gone) . (.gone)))
            flip finally (atomically leave) do
                answering connection do
                    (held, found) <- attached name home from
                    found <$ atomically (writeTVar given (Just held) >> modifyTVar' held.clients (client :))
                asking client
        Request.Start name called code -> do
            held <- sessionOf name
            bracket_ (atomically (modifyTVar' held.running (+ 1))) (atomically (modifyTVar' held.running (subtract 1))) do
                statement <- held.session.start called code
                _ <- try @ConnectionFailure (answering connection (pure ()))
                void statement.result
        Request.Find name called -> answering connection (sessionOf name >>= \held -> maybe False (const True) <$> held.session.find called)
        Request.Output name called -> do
            answering connection (void (statementOf name called))
            statement <- statementOf name called
            withStream statement.output \stream ->
                let sending = stream.next >>= \chunk -> tell connection chunk >> mapM_ (const sending) chunk
                 in sending
        Request.Result name called -> answering connection (statementOf name called >>= (.result))
        Request.Stop name called -> answering connection (statementOf name called >>= (.stop))
        Request.Forget name called -> answering connection (statementOf name called >>= (.forget))
        Request.End name -> answering connection (sessionOf name >>= endSession sessions name)
        Request.Snapshot name -> answering connection (sessionOf name >>= (.session.snapshot))
  where
    sessionOf name = Map.lookup name <$> readTVarIO sessions >>= maybe (throwIO (SessionFailure ("there is no session " <> name))) pure
    statementOf name called = sessionOf name >>= \held -> held.session.find called >>= maybe (throwIO (SessionFailure ("there is no statement " <> called))) pure
    -- The client answers in order, and says nothing else.
    asking client = do
        owed <- newTQueueIO
        race_
            (forever (atomically (readTQueue client.asked) >>= \(Question hash answer) -> atomically (writeTQueue owed answer) >> tell connection (Wanted hash)))
            (let listening = hear connection >>= mapM_ \bytes -> atomically (readTQueue owed >>= (`putTMVar` bytes)) >> listening in listening)
