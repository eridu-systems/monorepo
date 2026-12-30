-- | Runs relayer's test suite, or stands in for @claude@ or @agy@ when started as one.
module Main (main) where

import AccountSpec qualified
import AgySpec qualified
import AnswersSpec qualified
import ChatGPTSpec qualified
import ClaudeCodeSpec qualified
import ConversationSpec qualified
import FakeAgy qualified
import FakeClaude qualified
import OpenAISpec qualified
import RelayerSpec qualified
import System.Environment qualified as Environment
import Test.Tasty qualified as Tasty

-- | Runs the tests, or the stand-in for Claude Code or for the Antigravity CLI when started as one.
main :: IO ()
main =
    Environment.getArgs >>= \case
        "--fake-claude" : logFile : arguments -> FakeClaude.run logFile arguments
        "--fake-agy" : logFile : arguments -> FakeAgy.run logFile arguments
        _ -> Tasty.defaultMain (Tasty.testGroup "spec" [RelayerSpec.tests, AccountSpec.tests, AgySpec.tests, AnswersSpec.tests, ChatGPTSpec.tests, ClaudeCodeSpec.tests, ConversationSpec.tests, OpenAISpec.tests])
