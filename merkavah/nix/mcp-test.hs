-- | An agent with an MCP server, for the check that it can use it (./mcp-test.nix).
module Main (main) where

import Merkavah
import Merkavah.MCP (Transport (Command))
import Merkavah.MCP qualified as Mcp
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (tell)
import System.Environment (getEnv)

main :: IO ()
main = do
    haskell <- Replumb.tool "import Merkavah.Here\nimport Merkavah.MCP.Session\nuseServer \"barn\" -- the goats" ["useServer"]
    barn <- getEnv "BARN"
    merkavah (tester haskell barn "tester" <> Agent \ledger -> tell ledger "tester" "the check" "Go.")

tester :: Tool -> FilePath -> Mark -> Agent
tester haskell barn = prompt [("prompt", "You are being tested.")] <> conversation fake haskell (prompted (Folding.past fake)) <> Mcp.server "barn" (Command barn [])

fake :: Model
fake = model Endpoint{url = "http://127.0.0.1:8398/v1", key = NoKey, kind = Messages} "claude"
