-- | Tests of sources and streams.
module StreamSpec (tests) where

import Control.Concurrent.MVar (MVar, isEmptyMVar, modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar)
import Control.Exception (ErrorCall (..), finally, throwIO, try)
import Data.List (partition, sort)
import Kushim.Stream (Source (..), Stream (..), withStream)
import Kushim.Stream qualified as Stream
import Support
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "streams"
        [ testCase "a source is closed when its reader is done, or throws" $ do
            closed <- newEmptyMVar
            let source = Source \consume -> withStream (numbers [1 ..]) consume `finally` putMVar closed ()
            takeAll 2 source >>= (@?= [1, 2])
            takeMVar closed
            try (withStream source \_ -> throwIO (ErrorCall "reader")) >>= (@?= (Left (ErrorCall "reader") :: Either ErrorCall ()))
            takeMVar closed
        , testCase "map and filter" $
            ended (Stream.filter even (fmap (+ 1) (numbers [1 .. 6]))) >>= (@?= [2, 4, 6])
        , testCase "merge gives both sides, each in its order, and ends with the later" $ do
            merged <- ended (Stream.merge (numbers [1 .. 50]) (numbers [101 .. 200]))
            partition (<= 50) merged @?= ([1 .. 50], [101 .. 200])
            sort merged @?= [1 .. 50] <> [101 .. 200]
        , testCase "merge gives one side while the other waits" $ do
            gate <- newEmptyMVar
            takeAll 3 (Stream.merge (gated gate) (numbers [1 .. 3])) >>= (@?= [1, 2, 3])
        , testCase "merge throws what either side throws, though the other waits" $ do
            gate <- newEmptyMVar
            let failing = Source \consume -> consume Stream{next = throwIO (ErrorCall "source")}
            try (ended (Stream.merge (gated gate) failing)) >>= (@?= Left (ErrorCall "source"))
            try (ended (Stream.merge failing (gated gate))) >>= (@?= Left (ErrorCall "source"))
        , testCase "a source is read no further ahead than one value" $ do
            taken <- newMVar 0
            let counting = Source \consume -> consume Stream{next = modifyMVar taken \number -> pure (number + 1, Just (number + 1))}
            takeAll 5 (Stream.timeout 60 counting) >>= (@?= map Just [1 .. 5 :: Int])
            read' <- readMVar taken
            (read' <= 7) @?= True
        , testCase "timeout says when nothing came, and loses nothing" $ do
            gate <- newEmptyMVar
            withStream (Stream.timeout 0.01 (gated gate)) \stream -> do
                stream.next >>= (@?= Just Nothing)
                stream.next >>= (@?= Just Nothing)
                isEmptyMVar gate >>= (@?= True)
                putMVar gate (Just 1)
                let untilSome = stream.next >>= maybe (pure Nothing) (maybe untilSome (pure . Just))
                untilSome >>= (@?= Just 1)
                putMVar gate Nothing
                untilSome >>= (@?= Nothing)
        ]

numbers :: [Int] -> Source Int
numbers values = Source \consume -> do
    left <- newMVar values
    consume
        Stream
            { next = modifyMVar left \case
                [] -> pure ([], Nothing)
                value : later -> pure (later, Just value)
            }

-- | What is put in the variable, one value at a time.
gated :: MVar (Maybe Int) -> Source Int
gated gate = Source \consume -> consume Stream{next = takeMVar gate}
