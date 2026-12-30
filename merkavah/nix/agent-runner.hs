-- | What runs an agent that has its `main.hs` to itself. @check@ compiles it with this library instead, tells the agent if it has to run an earlier build with that, and prints the first error; @told BY@ says to the agent what is on the standard input; @refused@ prints which branches of its ledger get no answer from their model, each with since when and why, between tabs.
module Main (main) where

import Data.Foldable (for_)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Data.Time (getCurrentTime)
import Kushim (Mark (..))
import Kushim qualified
import Merkavah.Become qualified as Become
import Merkavah.Moment (shown)
import Merkavah.Refusals (Refusals (..), refusals)
import Merkavah.Run (ledgerPath, ownBranch, tell, withOwnLedger)
import System.Environment (getArgs, getEnv)

main :: IO ()
main =
    getArgs >>= \case
        ["check"] -> do
            own <- Become.program getEnv
            found <- onOwn (Become.foresee own)
            for_ found (Text.IO.putStrLn . Become.firstError)
        ["told", by] -> do
            text <- Text.IO.getContents
            onOwn \ledger branch -> tell ledger branch (Text.pack by) text
        ["refused"] -> do
            time <- getCurrentTime
            found <- onOwn \ledger _ -> Kushim.transact ledger (refusals time)
            for_ found \one -> Text.IO.putStrLn (Text.intercalate "\t" [one.branch.name, shown one.since, Text.take 300 (Text.unwords (Text.words one.why))])
        _ -> Become.run
  where
    onOwn action = do
        path <- ledgerPath
        branch <- ownBranch
        withOwnLedger path (`action` branch)
