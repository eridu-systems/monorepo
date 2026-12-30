-- | Tests of a session over a socket.
module Main (main) where

import Codec.Serialise (deserialise, serialise)
import Control.Concurrent.Async (withAsync)
import Control.Exception (bracket)
import Data.ByteString qualified as ByteString
import Facetious (KeyPair, close, connect, identity, loadKeyPair, receive, send)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket, SocketType (Stream))
import Network.Socket qualified as Socket
import Replumb.Session (serveSessions)
import Replumb.Wire (Candidate (..), Completions (..), Description (..), Display (..), Ending (..), Reply (..), Request (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

main :: IO ()
main = Tasty.defaultMain $ HUnit.testCase "a session runs what it is asked to, says what is printed, and stops" $ withSystemTempDirectory "session" \directory -> do
    keys <- loadKeyPair (directory <> "/identity")
    let address = SockAddrUnix (directory <> "/socket")
    listening <- socket
    Socket.bind listening address
    Socket.listen listening 8
    withAsync (serveSessions (pure . (== identity keys)) keys listening) \_ -> do
        conversing keys address \ask answered -> do
            ask (Run 0 "x = 20 + 1 :: Int")
            answered >>= ended 0 (Right (Just (Plain "bound x")))
            ask (Complete "mapM")
            answered >>= \case
                Completed "mapM" completions -> (completions.replacing, "mapM_" `elem` map (.label) completions.candidates) @?= (4, True)
                other -> HUnit.assertFailure (show other)
            ask (Describe "x")
            answered >>= (@?= Described "x" (Just Description{signature = "Int", documentation = Nothing}))
            ask (Run 1 "(putStrLn \"é\" >> pure (x * 2))")
            answered >>= (@?= Printed 1 "é\n")
            answered >>= ended 1 (Right (Just (Plain "42")))
            ask (Run 2 "Control.Concurrent.threadDelay maxBound")
            ask (Run 3 "cd \"/\"")
            answered >>= (@?= Ended 3 Ending{directory = "/", result = Right Nothing})
            ask (Stop 2)
            answered >>= \case
                Ended 2 Ending{result = Left _} -> pure ()
                other -> HUnit.assertFailure (show other)
        -- another has what was bound, and a directory of its own
        conversing keys address \ask answered -> do
            ask (Run 0 "x")
            answered >>= \case
                Ended 0 ending | ending.result == Right (Just (Plain "21")), ending.directory /= "/" -> pure ()
                other -> HUnit.assertFailure (show other)
  where
    ended number result = \case
        Ended number' ending | number' == number -> ending.result @?= result
        other -> HUnit.assertFailure (show other)

socket :: IO Socket
socket = Socket.socket AF_UNIX Stream Socket.defaultProtocol

conversing :: KeyPair -> SockAddr -> ((Request -> IO ()) -> IO Reply -> IO ()) -> IO ()
conversing keys address action = do
    calling <- socket
    Socket.connect calling address
    bracket (connect keys (== identity keys) calling) close \connection ->
        action (send connection . ByteString.toStrict . serialise) (timeout 60_000_000 (receive connection) >>= maybe (HUnit.assertFailure "it says nothing") (pure . deserialise . ByteString.fromStrict) . (>>= id))
