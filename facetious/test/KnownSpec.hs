-- | Servers that are asked about once.
module KnownSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Facetious
import Fixture (failure, listening)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "known servers"
        [ testCase "a server is asked about on first contact, and not again" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client) <- (,) <$> newKeys <*> newKeys
            serving server (directory </> "socket") do
                (greeting, asked) <- visit directory client True
                (greeting, asked) @?= (Just "welcome", [identity server])
                visit directory client False >>= (@?= (Just "welcome", []))
                -- its address is known by then
                (connectKnown (directory </> "known") "server" client >>= receive) >>= (@?= Just "welcome")
                failure (connectKnown (directory </> "known") "another" client) >>= (@?= UnknownServer "another")
        , testCase "a server that is declined is neither connected to nor remembered" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client) <- (,) <$> newKeys <*> newKeys
            serving server (directory </> "socket") do
                failure (visit directory client False) >>= (@?= UntrustedServer (identity server))
                readNames (directory </> "known") >>= (@?= Nothing)
        , testCase "a known server with another key is refused without asking" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client, former) <- (,,) <$> newKeys <*> newKeys <*> (identity <$> newKeys)
            addName (directory </> "known") "server" former
            serving server (directory </> "socket") do
                asked <- newMVar []
                failure (visiting asked directory client True) >>= (@?= UntrustedServer (identity server))
                readMVar asked >>= (@?= [])
        ]
  where
    serving keys path use = listening path \socket -> withAsync (serve Listener{keys, socket} (const (pure (Just ()))) (\() connection -> send connection "welcome")) (const use)
    -- What the server says, and whom the client was asked about.
    visit directory client agrees = do
        asked <- newMVar []
        (,) <$> visiting asked directory client agrees <*> readMVar asked
    visiting asked directory client agrees =
        meet (directory </> "known") "server" (UnixSocket (directory </> "socket")) (\server -> agrees <$ modifyMVar_ asked (pure . (server :))) client >>= receive
