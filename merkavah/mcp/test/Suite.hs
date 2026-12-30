-- | How the tests of MCP servers are run.
module Suite (suite) where

import FakeMCP (fakeProgram)
import System.Environment (getArgs)
import Test.Tasty (TestTree, defaultMain)

-- | Runs the tests, or with @--fake-mcp KIND@ a server itself, for the tests of programs.
suite :: TestTree -> IO ()
suite tests =
    getArgs >>= \case
        ["--fake-mcp", kind] -> fakeProgram kind
        _ -> defaultMain tests
