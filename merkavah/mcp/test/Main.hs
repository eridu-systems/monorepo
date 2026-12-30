-- | Run with @--fake-mcp KIND@ this is a server itself, for the tests of programs.
module Main (main) where

import FakeMCP (fakeProgram)
import OAuthSpec qualified
import SchemaSpec qualified
import ServerSpec qualified
import System.Environment (getArgs)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
    getArgs >>= \case
        ["--fake-mcp", kind] -> fakeProgram kind
        _ -> defaultMain (testGroup "mcp" [SchemaSpec.tests, OAuthSpec.tests, ServerSpec.tests])
