-- | An agent whose statements change this file, for the check of that (./become-test.nix).
module Main (main) where

import Control.Monad (when)
import Kushim (ofKind)
import Kushim qualified
import Merkavah
import Merkavah.Agent (onBranch)
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (tell)

main :: IO ()
main = do
    haskell <- Replumb.tool "import Merkavah.Program\nimport Replumb hiding (view)" []
    merkavah (tester haskell "tester" <> Agent \ledger -> onBranch ledger "tester" (Kushim.query (ofKind "told")) >>= \told -> when (null told) (tell ledger "tester" "the check" "Go."))

tester :: Tool -> Mark -> Agent
tester haskell = prompt [("prompt", "You count sheep.")] <> conversation fake haskell (prompted (Folding.past fake))

fake :: Model
fake = model Endpoint{url = "http://127.0.0.1:8399/v1", key = NoKey, kind = Messages} "claude"
