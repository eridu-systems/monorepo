-- | `feedback-append LEDGER`: puts the report on the standard input on the board, and writes what came of it. It can do everything to the ledger, so who hands it reports is another user, who can't.
module Main (main) where

import Codec.Serialise (deserialiseOrFail, serialise)
import Data.ByteString.Lazy qualified as Lazy
import Feedback.Report (Verdict (Unreadable), append)
import Kushim (withLedger)
import System.Environment (getArgs)

main :: IO ()
main = do
    [file] <- getArgs
    report <- deserialiseOrFail . Lazy.take 100_000 <$> Lazy.getContents
    verdict <- either (const (pure Unreadable)) (\it -> withLedger file (`append` it)) report
    Lazy.putStr (serialise verdict)
