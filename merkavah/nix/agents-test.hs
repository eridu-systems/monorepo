-- | An agent that knows of the others on its ledger, for the check that they talk (./agents-test.nix). It is told what is in @$TOLD@.
module Main (main) where

import Data.Text qualified as Text
import Merkavah
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (tell)
import System.Environment (lookupEnv)

main :: IO ()
main = do
    haskell <- Replumb.tool "import Control.Concurrent (threadDelay)\nimport Merkavah.Talk" ["agents", "tell"]
    own <- ownBranch
    merkavah (tester haskell own <> Agent \ledger -> lookupEnv "TOLD" >>= mapM_ (tell ledger own "ada" . Text.pack))

tester :: Tool -> Mark -> Agent
tester haskell own = (prompt [("prompt", "You are the " <> own.name <> ".")] <> conversation fake haskell (prompted (Folding.past fake))) own

fake :: Model
fake = model Endpoint{url = "http://127.0.0.1:8397/v1", key = NoKey, kind = Messages} "claude"
