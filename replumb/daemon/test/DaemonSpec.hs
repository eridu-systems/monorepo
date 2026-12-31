-- | Sessions in another process.
module DaemonSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (void)
import Data.IORef (newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Time (NominalDiffTime)
import Facetious (Address (UnixSocket), KeyPair, Listener (..), connect, dial, identity, listenAt, loadKeyPair)
import Replumb.Client
import Replumb.Daemon (serveSessions)
import Replumb.Remote (Home (..), SessionName, at, withSession)
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Rig

tests :: Rig -> TestTree
tests rig =
    testGroup
        "daemons"
        [ testCase "a session in another process is as one in this, and another process makes it again from what its client kept" do
            keys <- loadKeyPair (rig.directory </> "identity")
            values <- newIORef Map.empty
            let attached :: FilePath -> SessionName -> Snapshot -> (Kept -> IO a) -> IO a
                attached path name from action = withSession (at (dial (UnixSocket path) >>= connect keys (== identity keys))) name home (\hash -> Map.lookup hash <$> readIORef values) from \session -> keeping session from values >>= action
            from <- serving rig keys 60 "first" \path -> attached path "main" empty \kept -> do
                writeFile (rig.directory </> "Gone.hs") "module Gone where\ngone :: Int\ngone = 4\n"
                void (showing kept "load \"Gone.hs\"\nx <- pure (20 :: Int)\nlet f y = x + y\nputStrLn \"hi\"")
                showing kept "f 1" >>= (@?= "21")
                failing kept "undefined :: Int" >>= says "undefined"
                -- another client of the same session
                attached path "main" empty \other -> do
                    (outcome', _) <- run other.session "of the other" "x"
                    outcome' @?= Outcome{output = "20", failed = False}
                attached path "another" empty \other -> void (failing other "x")
                readIORef kept.snapshot
            removeFile (rig.directory </> "Gone.hs")
            serving rig keys 60 "second" \path -> attached path "main" from \kept -> do
                showing kept "(f 2, gone)" >>= (@?= "22\n4")
        , testCase "a statement goes on without its client, which finds it again" do
            keys <- loadKeyPair (rig.directory </> "identity")
            serving rig keys 60 "third" \path -> do
                let attached = withSession (at (dial (UnixSocket path) >>= connect keys (== identity keys))) "main" home (const (pure Nothing)) empty
                attached \session -> void (session.start "slow" "import Control.Concurrent\nputStrLn \"begun\"\nthreadDelay 300000\nputStrLn \"done\"")
                attached \session -> session.find "slow" >>= maybe (assertFailure "it is gone") (fmap fst . outcome) >>= (@?= Outcome{output = "begun\ndone\n", failed = False})
        , testCase "a daemon ends once nothing has needed it for as long as it was told" do
            keys <- loadKeyPair (rig.directory </> "identity")
            socket <- listenAt (UnixSocket (rig.directory </> "idle"))
            withAsync (serveSessions rig.interpreter 0.2 (pure . (== identity keys)) Listener{keys, socket}) \running -> do
                withSession (at (dial (UnixSocket (rig.directory </> "idle")) >>= connect keys (== identity keys))) "main" home (const (pure Nothing)) empty \session -> do
                    threadDelay 500000
                    (outcome', _) <- run session "one" "1 + 1"
                    outcome'.output @?= "2"
                timeout 5000000 (wait running) >>= (@?= Just ())
        ]
  where
    home = Home{directory = rig.directory, environment = Map.empty}

serving :: Rig -> KeyPair -> NominalDiffTime -> FilePath -> (FilePath -> IO a) -> IO a
serving rig keys patience name action = do
    let path = rig.directory </> name
    socket <- listenAt (UnixSocket path)
    withAsync (serveSessions rig.interpreter patience (pure . (== identity keys)) Listener{keys, socket}) \_ -> action path
