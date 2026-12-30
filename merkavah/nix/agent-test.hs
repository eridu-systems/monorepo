-- | An agent that is told to go, for the check that its program works (./agent-test.nix).
module Main (main) where

import Control.Monad (when)
import Kushim qualified
import Merkavah
import Merkavah.Agent (onBranch)
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (tell)

main :: IO ()
main = do
    haskell <- Replumb.tool "import Merkavah.Channel qualified as Channel\nimport Merkavah.Memory.Search qualified as Memory\nimport Merkavah.Talk\nimport Merkavah.Web\nboard = Channel.ledgerOf \"board\"" ["reply", "nonsense"]
    -- once, as it goes on by itself after a kill
    merkavah (tester haskell "tester" <> Agent \ledger -> onBranch ledger "tester" (Kushim.query (Kushim.ofKind "told")) >>= \before -> when (null before) (tell ledger "tester" "the check" "Go."))

tester :: Tool -> Mark -> Agent
tester haskell = prompt [("prompt", "You are being tested.")] <> conversation fake haskell (prompted (Folding.past fake))

fake :: Model
fake = model Endpoint{url = "http://127.0.0.1:8399/v1", key = NoKey, kind = Messages} "claude"
