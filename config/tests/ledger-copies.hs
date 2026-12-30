-- | Users of a served ledger, for ledger-copies.nix: one asks a question after another and prints the number and time of each once it is written, one answers each, one prints how many there are, and one who they are.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever, unless)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Facetious (addressFromText, connect, dial, identity, identityToText, loadKeyPair)
import Kushim (Entry (..), Event (..), Ledger, transact)
import Kushim qualified
import Kushim.Remote (withRemoteLedger)
import Kushim.Stream (Stream (..), withStream)
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

numbered :: Text -> Int -> Event
numbered kind number = Event{kind, header = mempty, body = Kushim.Text (Text.pack (show number))}

numberOf :: Entry -> Int
numberOf entry = read (Text.unpack entry.event.text)

main :: IO ()
main = do
    [role, at, key] <- getArgs
    hSetBuffering stdout LineBuffering
    address <- maybe (fail "no address") pure (addressFromText (Text.pack at))
    keys <- loadKeyPair key
    let using = withRemoteLedger (dial address >>= connect keys (const True))
    case role of
        "ask" -> using ask
        "answer" -> using answer
        "count" -> using count
        _ -> putStrLn (Text.unpack (identityToText (identity keys)))

ask, answer, count :: Ledger -> IO ()
ask ledger = forever do
    number <- transact ledger do
        newest <- listToMaybe <$> Kushim.query (Kushim.newest 1 (Kushim.ofKind "asked"))
        let number = maybe 1 ((+ 1) . numberOf) newest
        number <$ Kushim.extend "main" (numbered "asked" number)
    now <- getPOSIXTime
    putStrLn (show number <> " " <> show (floor now :: Int))
    threadDelay 5_000
answer ledger = withStream (Kushim.follow ledger "main" "answerer" (Kushim.ofKind "asked")) \stream -> forever do
    asked <- stream.next >>= maybe (fail "the branch ended") pure
    transact ledger (Kushim.extend "answers" (numbered "answered" (numberOf asked)) >> Kushim.mark "answerer" asked.ref)
-- Waits for the answers, which are to be one for each question, in order.
count ledger = do
    (asked, answered) <- transact ledger do
        asked <- map numberOf <$> Kushim.query (Kushim.ofKind "asked")
        answered <- map numberOf <$> Kushim.query (Kushim.ofKind "answered")
        unless (fromMaybe 0 (listToMaybe (reverse answered)) == length asked) Kushim.retry
        pure (asked, answered)
    unless (asked == [1 .. length asked] && answered == asked) (fail (show (asked, answered)))
    print (length asked)
