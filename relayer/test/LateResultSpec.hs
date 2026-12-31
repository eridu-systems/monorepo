-- | The real @agy@ and a tool that takes longer than it would wait.
module LateResultSpec (tests) where

import Control.Concurrent qualified as Concurrent
import Data.Text qualified as Text
import Fixture
import RealAgy
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.localOption (Tasty.mkTimeout 400000000) $ HUnit.testCase "a tool whose result comes after the 180 seconds the CLI gives a call is answered, as the pinned CLI is patched" $ withAgy \_ fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
        (_, called) <- ask fixture (withTools (flash asked))
        called ! "stop_reason" @?= "tool_use"
        Concurrent.threadDelay 190000000
        (status, answered) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResult (toolUse called) "sunny"])))
        status @?= 200
        HUnit.assertBool (show answered) ("sunny" `Text.isInfixOf` replyText answered)
