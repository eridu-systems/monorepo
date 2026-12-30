-- | Tests of what is left when a process is killed: one that writes to the file, and the service that has it.
module ServiceSpec (tests, server) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, forConcurrently, withAsync)
import Control.Exception (bracket, try)
import Control.Monad (forM, forM_, replicateM, replicateM_, void)
import Data.List (isSubsequenceOf, sort)
import Data.Maybe (catMaybes)
import Data.Text qualified as Text
import Facetious (Address (..), ConnectionFailure, KeyPair, Listener (..), connect, dial, identity, listenAt, loadKeyPair, newKeys, serve)
import Kushim (Entry (..), Ledger)
import Kushim qualified
import Kushim.Remote (Access (..), serveLedger, withRemoteLedger)
import Kushim.Stream (Stream (..), withStream)
import Support
import System.FilePath ((<.>))
import System.IO (Handle, hFlush, hGetLine, stdout)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "killed"
        [ testCase "what a writer said is there is there when it is killed" $ withFile \path -> forM_ [1 .. 5 :: Int] \turn -> do
            reported <- killedAfter ["append", path, "writer" <> show turn, "100000"] \output -> replicateM (20 * turn) (Text.pack <$> hGetLine output)
            there <- Kushim.withLedger path \ledger -> texts <$> transact ledger (Kushim.query mempty)
            assertBool "an event that was reported is gone" (reported `isSubsequenceOf` there)
        , testCase "a service that is killed loses nothing that it said is there, and those who use it go on when it is back" $ withFile \path -> do
            host <- newKeys
            writers <- replicateM 4 newKeys
            service <- identity <$> loadKeyPair (path <.> "key")
            let asClient :: KeyPair -> (Ledger -> IO a) -> IO a
                asClient keys = withRemoteLedger (dial (UnixSocket (path <.> "socket")) >>= connect keys (== service))
                life seconds = killedAfter ["serve", path] \output -> hGetLine output >> threadDelay (seconds * 1_000_000)
                say ledger text = transact ledger (Kushim.extend "main" (note text))
                write number ledger =
                    catMaybes <$> forM [1 .. 200 :: Int] \count -> do
                        let text = Text.pack (show number <> "/" <> show count)
                        threadDelay 10_000
                        -- One that was cut as it committed may be there or not.
                        either (\(_ :: ConnectionFailure) -> Nothing) (const (Just text)) <$> try (say ledger text)
                untilEnd stream = stream.next >>= maybe (pure []) \entry -> if entry.event.text == "end" then pure [] else (entry.event.text :) <$> untilEnd stream
            (followed, reported) <- withAsync (replicateM_ 3 (life 1) >> life 3600) \_ -> do
                threadDelay 500_000
                asClient host \owner -> do
                    let untilDone action = try action >>= either (\(_ :: ConnectionFailure) -> untilDone action) pure
                    untilDone (void (say owner "open"))
                    concurrently (withStream (Kushim.followAfter owner "main" Nothing mempty) untilEnd) do
                        reported <- forConcurrently (zip [1 :: Int ..] writers) \(number, keys) -> asClient keys (write number)
                        reported <$ say owner "end"
            there <- Kushim.withLedger path \ledger -> texts <$> transact ledger (Kushim.query mempty)
            forM_ reported \own -> assertBool "an event that was reported is gone" (own `isSubsequenceOf` there)
            followed <> ["end"] @?= there
            length (sort (concat reported)) > 700 @?= True
        ]

-- | Runs a helper for as long as the action reads what it prints, and kills it.
killedAfter :: [String] -> (Handle -> IO a) -> IO a
killedAfter arguments use = do
    command <- helper arguments
    bracket (createProcess command{std_out = CreatePipe}) (\(_, _, _, process) -> getPid process >>= mapM_ (signalProcess sigKILL) >> waitForProcess process) \case
        (_, Just output, _, _) -> use output
        _ -> fail "it has no output"

-- | Serves the ledger in the file, at the socket and with the key beside it.
server :: FilePath -> IO ()
server path = do
    keys <- loadKeyPair (path <.> "key")
    socket <- listenAt (UnixSocket (path <.> "socket"))
    putStrLn "listening" >> hFlush stdout
    Kushim.withLedger path \ledger -> serve Listener{keys, socket} (pure . Just) \_ -> serveLedger Writing ledger
