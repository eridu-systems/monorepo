-- | The handshake: both ends learn who the other is, and an end that isn't who it claims to be gets nothing.
module HandshakeSpec (tests) where

import Control.Concurrent.Async (concurrently, race_, withAsync)
import Control.Exception (SomeException, finally, try)
import Control.Monad (void)
import Data.Bits (xor)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Facetious
import Facetious.Internal.Handshake (accept)
import Facetious.Internal.XWing (KeyPair (..))
import Fixture (failure, socketPair)
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "handshake"
        [ testCase "each end learns the other's identity, and they converse both ways" do
            client <- newKeys
            server <- newKeys
            socketPair \(near, far) -> do
                (ours, (whoConnected, theirs)) <- concurrently (connect client (== identity server) near) (welcome server far)
                whoConnected @?= identity client
                send ours "question"
                receive theirs >>= (@?= Just "question")
                send theirs "answer"
                receive ours >>= (@?= Just "answer")
        , testCase "a server with another key is refused, and learns nothing of the client" do
            client <- newKeys
            server <- newKeys
            expected <- identity <$> newKeys
            socketPair \(near, far) -> do
                (ours, theirs) <- concurrently (failure (connect client (== expected) near)) (failure (accept server far))
                ours @?= UntrustedServer (identity server)
                theirs @?= Cut
        , testCase "a server that shows a public key without having its secret is refused" do
            client <- newKeys
            victim <- newKeys
            impostor <- pretendingToBe victim
            socketPair \(near, far) -> do
                (ours, _) <- concurrently (failure (connect client (== identity victim) near)) (outcome (welcome impostor far) `finally` Socket.close far)
                ours `elemOf` [Forged, Cut]
        , testCase "a client that shows a public key without having its secret is refused" do
            server <- newKeys
            victim <- newKeys
            impostor <- pretendingToBe victim
            socketPair \(near, far) -> do
                (_, theirs) <- concurrently (outcome (connect impostor (== identity server) near)) (failure (accept server far) `finally` Socket.close far)
                theirs `elemOf` [Forged, Cut]
        , testCase "a byte changed on the way, wherever it is, ends the handshake" do
            client <- newKeys
            server <- newKeys
            -- what each end sends: its messages' boundaries, and places between them
            for_ [0, 500, 1215, 1216, 2351, 2352, 3000, 3583, 3584, 3599, 3600, 3615] \place -> tampered client server (Just place) Nothing >>= (@?= Nothing)
            for_ [0, 1119, 1120, 2000, 2351, 2352, 2367, 2368, 3503, 3504, 3519, 3522] \place -> tampered client server Nothing (Just place) >>= (@?= Nothing)
            tampered client server Nothing Nothing >>= (@?= Just "hello")
        ]
  where
    welcome keys socket = do
        (client, connection) <- accept keys socket
        (client, connection) <$ send connection ""
    pretendingToBe victim = do
        own <- newKeys
        pure own{public = victim.public}
    elemOf found wanted = if found `elem` wanted then pure () else assertFailure (show found)
    -- What the server hears of a client's hello through a relay that changes the byte at a place of what the client sends, and of what the server does.
    tampered client server up down = socketPair \(near, relayNear) -> socketPair \(relayFar, far) ->
        withAsync (race_ (relay up relayNear relayFar) (relay down relayFar relayNear) `finally` (Socket.close relayNear >> Socket.close relayFar)) \_ -> do
            (_, heard) <-
                concurrently
                    (outcome (connect client (== identity server) near >>= \connection -> send connection "hello") `finally` hangUp near)
                    (outcome (welcome server far >>= receive . snd) `finally` hangUp far)
            pure (either (const Nothing) id heard)
    hangUp socket = void (try @SomeException (Socket.shutdown socket Socket.ShutdownBoth))

outcome :: IO result -> IO (Either SomeException result)
outcome action = try (timeout 20_000_000 action) >>= either (pure . Left) (maybe (assertFailure "it hangs") (pure . Right))

relay :: Maybe Int -> Socket -> Socket -> IO ()
relay place from to = go 0
  where
    go passed = do
        bytes <- Socket.recv from 4096
        if ByteString.null bytes
            then pure ()
            else Socket.sendAll to (changed passed bytes) >> go (passed + ByteString.length bytes)
    changed passed bytes = case subtract passed <$> place of
        Just index | index >= 0, (before, rest) <- ByteString.splitAt index bytes, Just (byte, after) <- ByteString.uncons rest -> before <> ByteString.cons (byte `xor` 1) after
        _ -> bytes
