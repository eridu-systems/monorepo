-- | Tests of a ledger served over a socket: who may do what, and what ends a transaction. What transactions, queries and `Kushim.follow` do there, the other specs test as they do on a file.
module RemoteSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, poll, race_, wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (try)
import Control.Monad (forever, void, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isNothing)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Database.SQLite.Simple qualified as SQLite
import Facetious (ConnectionFailure (..))
import Facetious qualified
import Kushim (Entry (..), LedgerError (..), SQLData (..), Where (..))
import Kushim qualified
import Kushim.Internal.Remote (serveLedgerWithin, withRemoteLedgerWithin)
import Kushim.Internal.Transaction (Ledger (..))
import Kushim.Remote (Access (..), withRemoteLedger)
import Network.Socket qualified as Socket
import Support
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "remote"
        [ testCase "an identity that may read reads and follows, and can't write" $ withTestLedger \ledger -> serving 10 ledger \service -> do
            first <- transact ledger (Kushim.extend "main" (note "first"))
            withRemoteLedger (snd <$> service.reader) \remote -> do
                texts <$> takeAll 1 (Kushim.follow remote "main" "reader" mempty) >>= (@?= ["first"])
                try (transact remote (Kushim.extend "main" (note "refused"))) >>= (@?= Left ReadOnly)
                try (transact remote (Kushim.mark "main" first)) >>= (@?= Left ReadOnly)
                transact remote (Kushim.query mempty) >>= (@?= ["first"]) . texts
            withRemoteLedger (snd <$> service.writer) \remote -> void (transact remote (Kushim.extend "main" (note "second")))
            transact ledger (Kushim.query mempty) >>= (@?= ["first", "second"]) . texts
        , testCase "an identity that has no access is refused" $ withTestLedger \ledger -> serving 10 ledger \service ->
            try (withRemoteLedger (snd <$> service.stranger) \remote -> transact remote (Kushim.lookup "main")) >>= (@?= Left Refused)
        , testCase "SQLite itself lets a reader's transaction write nothing" $ withTestLedger \ledger@(Ledger run) -> do
            try (run Reading (Kushim.extend "main" (note "refused"))) >>= \case
                Left SQLite.SQLError{sqlError} -> sqlError @?= SQLite.ErrorReadOnly
                Right _ -> assertFailure "it wrote"
            transact ledger (Kushim.query mempty) >>= (@?= [])
        , testCase "a condition that SQLite refuses says why, and the ledger goes on" $ withServedLedger \remote -> do
            let refused condition =
                    try (transact remote (Kushim.query condition)) >>= \case
                        Left (Remote _) -> pure ()
                        other -> assertFailure (show other)
            refused (Where "nonsense" [])
            refused (Where "position = ?" [])
            refused (Where "position = ?" [SQLNull, SQLNull])
            refused (Where "TRUE) UNION SELECT 1 AS position, 2, 3, 4 WHERE (TRUE" [])
            void (transact remote (Kushim.extend "main" (note "after")))
            transact remote (Kushim.query (Where "ref IS NOT ? AND position > ? AND position < ? AND body IS NOT ?" [SQLNull, SQLInteger 0, SQLFloat 1.5, SQLBlob "\0"])) >>= (@?= ["after"]) . texts
        , testCase "an event of a few megabytes goes there and back" $ withServedLedger \remote -> do
            let long = note (Text.replicate 1_000_000 "né\0")
            ref <- transact remote (Kushim.extend "main" long)
            entry <- transact remote (Kushim.get ref)
            entry.event == long @?= True
        , testCase "a transaction that wrote and whose client goes silent is undone, and throws" $ withTestLedger \ledger -> serving 0.2 ledger \service ->
            withRemoteLedger (snd <$> service.writer) \remote -> do
                (written, silence) <- (,) <$> newEmptyMVar <*> newEmptyMVar
                let silent = Kushim.extend "main" (note "undone") >> Kushim.extend "main" (note (during (putMVar written () >> readMVar silence)))
                withAsync (try (transact remote silent)) \client -> do
                    takeMVar written
                    inTime (transact ledger (Kushim.extend "main" (note "kept")))
                    putMVar silence ()
                    wait client >>= (@?= Left LeaseExpired)
                void (transact remote (Kushim.extend "main" (note "after")))
                transact remote (Kushim.query mempty) >>= (@?= ["kept", "after"]) . texts
        , testCase "a query that doesn't end is stopped, and throws" $ withTestLedger \ledger -> serving 0.2 ledger \service -> do
            void (transact ledger (Kushim.extend "main" (note "one")))
            withRemoteLedger (snd <$> service.reader) \remote ->
                try (transact remote (Kushim.query (endless ""))) >>= (@?= Left LeaseExpired)
            withRemoteLedger (snd <$> service.writer) \remote ->
                try (transact remote (Kushim.extend "main" (note "undone") >> Kushim.query (endless ""))) >>= (@?= Left LeaseExpired)
            transact ledger (Kushim.query mempty) >>= (@?= ["one"]) . texts
        , testCase "a transaction that is cancelled in the middle of a query is undone at once" $ withTestLedger \ledger -> serving 3600 ledger \service ->
            withRemoteLedger (snd <$> service.writer) \remote -> do
                asked <- newEmptyMVar
                withAsync (transact remote (Kushim.extend "main" (note "undone") >> Kushim.query (endless (during (putMVar asked ()))))) \client ->
                    takeMVar asked >> cancel client
                inTime (transact ledger (Kushim.extend "main" (note "kept")))
                transact ledger (Kushim.query mempty) >>= (@?= ["kept"]) . texts
        , testCase "a connection cut in the middle of a transaction undoes it, and it runs once more" $ withTestLedger \ledger -> serving 3600 ledger \service -> do
            sockets <- newIORef []
            withRemoteLedger (recording sockets service.writer) \remote -> do
                inTime (transact remote (Kushim.extend "main" (note "first") >> Kushim.extend "main" (note (during (cutAll sockets)))))
                transact ledger (Kushim.query mempty) >>= (@?= ["first", "during"]) . texts
                length <$> readIORef sockets >>= (@?= 2)
        , testCase "a transaction that brings its connection down each time throws" $ servingBy (\_ connection -> void (Facetious.receive connection)) \service ->
            withRemoteLedger (snd <$> service.writer) \remote ->
                inTime (try (transact remote (Kushim.extend "main" (note "undone"))) >>= (@?= Left Cut))
        , testCase "an idle connection that was cut is replaced by a new one" $ withTestLedger \ledger -> serving 10 ledger \service -> do
            sockets <- newIORef []
            withRemoteLedger (recording sockets service.writer) \remote -> do
                void (transact remote (Kushim.extend "main" (note "one")))
                void (transact remote (Kushim.extend "main" (note "two")))
                length <$> readIORef sockets >>= (@?= 1)
                cutAll sockets
                void (transact remote (Kushim.extend "main" (note "three")))
                length <$> readIORef sockets >>= (@?= 2)
            transact ledger (Kushim.query mempty) >>= (@?= ["one", "two", "three"]) . texts
        , testCase "one that waits outlasts the lease and holds nobody up" $ withTestLedger \ledger -> serving 0.1 ledger \service ->
            withRemoteLedger (snd <$> service.writer) \remote -> do
                let waiting = do
                        _ <- Kushim.extend "waiter" (note "waiter")
                        main <- Kushim.lookup "main"
                        when (isNothing main) Kushim.retry
                withAsync (transact remote waiting) \waiter -> do
                    threadDelay 500_000
                    inTime (transact ledger (Kushim.extend "other" (note "other")))
                    threadDelay 500_000
                    inTime (transact ledger (Kushim.extend "main" (note "main")))
                    wait waiter
                transact ledger (Kushim.query mempty) >>= (@?= ["other", "main", "waiter"]) . texts
        , testCase "one that waits goes on while the service is alive, and over a new connection once it has vanished" $ withTestLedger \ledger -> vanishing 0.3 ledger \vanish service ->
            withRemoteLedgerWithin 0.3 (snd <$> service.writer) \remote ->
                withAsync (transact remote (Kushim.lookup "main" >>= maybe Kushim.retry pure)) \waiter -> do
                    threadDelay 1_500_000
                    isNothing <$> poll waiter >>= (@?= True)
                    vanish
                    threadDelay 1_500_000
                    ref <- transact ledger (Kushim.extend "main" (note "main"))
                    inTime (wait waiter >>= (@?= ref))
        , testCase "an idle connection whose service has vanished is replaced by a new one" $ withTestLedger \ledger -> vanishing 1 ledger \vanish service ->
            withRemoteLedgerWithin 1 (snd <$> service.writer) \remote -> do
                void (transact remote (Kushim.extend "main" (note "one")))
                vanish
                let long = Text.replicate 1_000_000 "long"
                inTime (transact remote (Kushim.extend "main" (note long)))
                transact ledger (Kushim.query mempty) >>= (@?= True) . (== ["one", long]) . texts
        , testCase "a service that vanishes before the handshake is given up on" $
            withRemoteLedgerWithin 0.1 (forever (threadDelay 1_000_000)) \remote ->
                inTime (try (transact remote (Kushim.lookup "main")) >>= (@?= Left Cut))
        ]
  where
    recording sockets connecting = do
        (socket, connection) <- connecting
        connection <$ modifyIORef' sockets (socket :)
    cutAll sockets = readIORef sockets >>= mapM_ (`Socket.shutdown` Socket.ShutdownBoth)

-- | Serves the ledger with this lease. The action has one connection's service stop without closing it.
vanishing :: NominalDiffTime -> Ledger -> (IO () -> Service -> IO a) -> IO a
vanishing lease ledger use = do
    vanished <- newEmptyMVar
    servingBy
        (\access connection -> race_ (serveLedgerWithin lease access ledger connection) (takeMVar vanished) >> forever (threadDelay 1_000_000))
        (use (putMVar vanished ()))

-- | A text of the client's whose making does this, in the middle of the transaction that sends it.
during :: IO () -> Text.Text
during action = unsafePerformIO ("during" <$ action)
{-# NOINLINE during #-}

-- | A condition that SQLite never finishes with, if there is an event to ask it of.
endless :: Text.Text -> Where
endless given = Where "(WITH RECURSIVE number (n) AS (SELECT 1 UNION ALL SELECT n + 1 FROM number) SELECT count(*) FROM number) > ?" [SQLText given]

-- | Fails if the ledger is held for longer than it takes to undo a transaction.
inTime :: IO a -> IO ()
inTime action = timeout 20_000_000 action >>= maybe (assertFailure "the ledger was held") (const (pure ()))
