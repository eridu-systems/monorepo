-- | An agent that is told to go, for the check that its program works (./agent-test.nix).
module Main (main) where

import Merkavah
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (tell)

main :: IO ()
main = do
    haskell <- Replumb.tool "import Merkavah.Channel qualified as Channel\nimport Merkavah.Memory.Search qualified as Memory\nimport Merkavah.Talk\nimport Merkavah.Web\nboard = Channel.ledgerOf \"board\"" ["reply", "nonsense"]
    merkavah (tester haskell "tester" <> Agent \ledger -> tell ledger "tester" "the check" "Go.")

tester :: Tool -> Mark -> Agent
tester haskell = prompt [("prompt", "You are being tested.")] <> conversation fake haskell (prompted (Folding.past fake))

fake :: Model
fake = model Endpoint{url = "http://127.0.0.1:8399/v1", key = NoKey, kind = Messages} "claude"
