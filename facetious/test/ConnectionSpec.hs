-- | What a connection does with messages, and with being cut.
module ConnectionSpec (tests) where

import Control.Concurrent.Async (concurrently, forConcurrently_)
import Control.Exception (mask_)
import Control.Monad (replicateM)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Set qualified as Set
import Facetious
import Facetious.Internal.Handshake (accept)
import Facetious.Internal.Noise qualified as Noise
import Fixture (connected, failure, socketPair)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "connection"
        [ testCase "messages of any length arrive whole" $ connected \ours theirs ->
            for_ [0, 1, 65518, 65519, 131036, 3_000_000] \size -> do
                let message = ByteString.pack (take size (cycle [0 .. 250]))
                (_, heard) <- concurrently (send ours message) (receive theirs)
                (ByteString.length <$> heard, heard == Just message) @?= (Just size, True)
        , testCase "threads that send at once don't mix their messages" $ connected \ours theirs -> do
            let messages = [ByteString.replicate 100_000 byte | byte <- [1 .. 20]]
            (_, heard) <- concurrently (forConcurrently_ messages (send ours)) (replicateM 20 (receive theirs))
            Set.fromList heard == Set.fromList (map Just messages) @?= True
        , testCase "a closed connection ends, after what was sent on it" $ connected \ours theirs -> do
            send ours "last"
            close ours
            receive theirs >>= (@?= Just "last")
            replicateM 2 (receive theirs) >>= (@?= [Nothing, Nothing])
            failure (send ours "more") >>= (@?= Cut)
            close ours
        , testCase "a cut connection is told from a closed one" do
            client <- newKeys
            server <- newKeys
            socketPair \(near, far) -> do
                (ours, _) <- concurrently (connect client (== identity server) near) (accept server far >>= \(_, theirs) -> send theirs "" >> send theirs "half" >> Socket.close far)
                receive ours >>= (@?= Just "half")
                failure (receive ours) >>= (@?= Cut)
        , testCase "a masked receive that is interrupted loses nothing" $ connected \ours theirs -> do
            timeout 1000 (receive theirs) >>= (@?= Nothing)
            let messages = map (Char8.pack . show) [1 .. 500 :: Int]
            (_, heard) <- concurrently (for_ messages (send ours)) (replicateM 500 (patiently theirs))
            heard @?= messages
        , testCase "after a send that is interrupted nothing more is sent" $ connected \ours _ -> do
            timeout 200_000 (send ours (ByteString.replicate 50_000_000 1)) >>= (@?= Nothing)
            failure (send ours "more") >>= (@?= Cut)
        , testCase "a frame shorter than its tag is forged" do
            client <- newKeys
            server <- newKeys
            socketPair \(near, far) -> do
                (_, (_, theirs)) <- concurrently (connect client (== identity server) near) (accept server far >>= \(who, theirs) -> (who, theirs) <$ send theirs "")
                Socket.sendAll near "\0\4abcd"
                failure (receive theirs) >>= (@?= Forged)
        , testCase "a truncated tag isn't checked in part" do
            let cipher = fst (Noise.split (Noise.initial "test"))
                (sealed, _) = Noise.encrypt cipher "" ""
            (fst <$> Noise.decrypt cipher "" sealed) @?= Just ""
            (fst <$> Noise.decrypt cipher "" (ByteString.take 8 sealed)) @?= Nothing
        ]
  where
    -- Interrupted every few microseconds until a message is there.
    patiently connection = mask_ (timeout 50 (receive connection)) >>= maybe (patiently connection) (maybe (fail "it ended") pure)
