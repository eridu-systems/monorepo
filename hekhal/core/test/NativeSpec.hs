-- | Tests of the turns of a program in a window, which here is the test.
module NativeSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Hekhal.Internal.Look (light)
import Hekhal.Internal.Native
import Hekhal.Scene (Scene (..))
import System.Timeout (timeout)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Native"
        [ HUnit.testCase "all that has come is drawn once" $ running \say said _ -> do
            say (Just [Typed "a", Typed "b", Typed "c"])
            said >>= (@?= "3")
            say (Just [Typed "d"])
            said >>= (@?= "4")
        , HUnit.testCase "what a program's thread says is drawn" $ running \say said post -> do
            say (Just [])
            said >>= (@?= "0")
            post 5
            said >>= (@?= "5")
        , HUnit.testCase "what a program's threads say at once comes after the window's size" $ do
            told <- newTVarIO ""
            turns <- newTVarIO [Just [Sized 2 1], Nothing]
            let window = Window{next = atomically (stateTVar turns (\left -> (concat <$> sequence (take 1 left), drop 1 left))), wake = pure (), present = atomically . writeTVar told . (.title), copy = const (pure ()), browse = const (pure False)}
            timeout 5_000_000 (run window (\post -> 0 <$ post 5) (\input _ -> pure (Just (case input of Left there -> there; Right _ -> 1))) screen) >>= (@?= Just ())
            readTVarIO told >>= (@?= "5")
        , HUnit.testCase "a program ends with its window" $ do
            let gone = Window{next = pure Nothing, wake = pure (), present = const (pure ()), copy = const (pure ()), browse = const (pure False)}
            timeout 5_000_000 (run gone (const (pure 0)) (\_ -> pure . Just) screen) >>= (@?= Just ())
        ]
  where
    screen count = Screen{look = light "", title = Text.show (count :: Int), scene = Scene Map.empty Nothing, leaf = Leaf 0 Map.empty True (Plane "" Map.empty), typing = False, heard = Map.empty}
    -- a program that counts what is typed, or is as its thread says
    running test = do
        (telling, told, posting) <- (,,) <$> newTQueueIO <*> newTQueueIO <*> newEmptyTMVarIO
        let window = Window{next = atomically (readTQueue telling), wake = atomically (writeTQueue telling (Just [])), present = atomically . writeTQueue told . (.title), copy = const (pure ()), browse = const (pure False)}
            update input count = pure (Just (case input of Left there -> there; Right (Typed _) -> count + 1; Right _ -> count))
        done <- withAsync (run window (\post -> 0 <$ atomically (putTMVar posting post)) update screen) \_ -> do
            post <- atomically (takeTMVar posting)
            timeout 5_000_000 (test (atomically . writeTQueue telling) (atomically (readTQueue told)) post)
        done @?= Just ()
