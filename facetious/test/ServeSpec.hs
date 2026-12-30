-- | Services: which facet each identity gets, over one Unix socket and from one user.
module ServeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facetious
import Facetious.Internal.Serve (serveAuthorizedBy)
import Fixture (failure, listening)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

data Facet = Everything | Reading
    deriving stock (Show)

tests :: TestTree
tests =
    testGroup
        "serve"
        [ testCase "two identities of one user get a facet each, and a third is refused" $ withSystemTempDirectory "facetious" \directory -> do
            (server, owner, reader, stranger) <- (,,,) <$> newKeys <*> newKeys <*> newKeys <*> newKeys
            addName (directory </> "petnames") "owner" (identity owner)
            addName (directory </> "petnames") "reader" (identity reader)
            let facetOf client = do
                    names <- maybe Map.empty id <$> readNames (directory </> "petnames")
                    pure case nameOf names client of
                        Just "owner" -> Just Everything
                        Just "reader" -> Just Reading
                        _ -> Nothing
            listening (directory </> "socket") \socket -> withAsync (serve Listener{keys = server, socket} facetOf (\facet connection -> send connection (textOf facet))) \_ -> do
                let ask keys = dial (UnixSocket (directory </> "socket")) >>= connect keys (== identity server) >>= \connection -> (,) <$> receive connection <*> receive connection
                ask owner >>= (@?= (Just "Everything", Nothing))
                ask reader >>= (@?= (Just "Reading", Nothing))
                failure (ask stranger) >>= (@?= Refused)
        , testCase "a machine's list refuses those it doesn't have, before the service is asked" $ withSystemTempDirectory "facetious" \directory -> do
            (server, listed, unlisted) <- (,,) <$> newKeys <*> newKeys <*> newKeys
            addName (directory </> "authorized") "listed" (identity listed)
            asked <- newMVar Set.empty
            serving directory server (\client -> Just () <$ modifyMVar_ asked (pure . Set.insert client)) \visit -> do
                visit listed >>= (@?= Just "welcome")
                failure (visit unlisted) >>= (@?= Refused)
                readMVar asked >>= (@?= Set.singleton (identity listed))
        , testCase "a machine's list that is malformed lets nobody connect" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client) <- (,) <$> newKeys <*> newKeys
            writeFile (directory </> "authorized") ("client " <> show (identity client) <> "\nnonsense\n")
            serving directory server (const (pure (Just ()))) \visit -> failure (visit client) >>= (@?= Cut)
        , testCase "a client that talks nonsense, and one that says nothing, keep nobody else waiting" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client) <- (,) <$> newKeys <*> newKeys
            serving directory server (const (pure (Just ()))) \visit -> do
                silent <- dial (UnixSocket (directory </> "socket"))
                noisy <- dial (UnixSocket (directory </> "socket"))
                Socket.sendAll noisy "GET / HTTP/1.1\r\n\r\n"
                Socket.shutdown noisy Socket.ShutdownSend
                visit client >>= (@?= Just "welcome")
                Socket.close silent >> Socket.close noisy
        , testCase "a conversation that throws cuts the connection" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client) <- (,) <$> newKeys <*> newKeys
            listening (directory </> "socket") \socket -> withAsync (serve Listener{keys = server, socket} (const (pure (Just ()))) (\() _ -> ioError (userError "the test's own"))) \_ ->
                failure (dial (UnixSocket (directory </> "socket")) >>= connect client (== identity server) >>= receive) >>= (@?= Cut)
        , testCase "the conversations end with the service" $ withSystemTempDirectory "facetious" \directory -> do
            (server, client) <- (,) <$> newKeys <*> newKeys
            listening (directory </> "socket") \socket -> do
                connection <- withAsync (serve Listener{keys = server, socket} (const (pure (Just ()))) (\() connection -> send connection "welcome" >> threadDelay maxBound)) \_ -> do
                    connection <- dial (UnixSocket (directory </> "socket")) >>= connect client (== identity server)
                    connection <$ (receive connection >>= (@?= Just "welcome"))
                timeout 10_000_000 (failure (receive connection)) >>= (@?= Just Cut)
        ]
  where
    serving directory server facetOf use =
        listening (directory </> "socket") \socket ->
            withAsync (serveAuthorizedBy (directory </> "authorized") Listener{keys = server, socket} facetOf (\() connection -> send connection "welcome")) \_ ->
                use \client -> dial (UnixSocket (directory </> "socket")) >>= connect client (== identity server) >>= receive
    textOf = \case
        Everything -> "Everything"
        Reading -> "Reading"
