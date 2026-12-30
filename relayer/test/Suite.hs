-- | How relayer's tests are run.
module Suite (suite) where

import FakeAgy qualified
import FakeClaude qualified
import System.Environment qualified as Environment
import Test.Tasty qualified as Tasty

-- | Runs the tests, or the stand-in for Claude Code or for the Antigravity CLI when started as one.
suite :: Tasty.TestTree -> IO ()
suite tests =
    Environment.getArgs >>= \case
        "--fake-claude" : logFile : arguments -> FakeClaude.run logFile arguments
        "--fake-agy" : logFile : arguments -> FakeAgy.run logFile arguments
        _ -> Tasty.defaultMain tests
