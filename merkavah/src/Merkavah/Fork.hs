-- | Forks: those that an agent makes by a statement, and those that are asked for on its branch.
module Merkavah.Fork (fork, endFork, forkAsked, forking, unanswered, nameOf) where

import Control.Applicative ((<|>))
import Control.Monad (unless, void)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Event (..), Mark (..), Ref (..), SQLData (SQLText), Transaction, Where (..), ofKind, written)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Me (Me, asMe)
import Merkavah.Moment (Moment)
import Merkavah.Run (forkTold)
import Merkavah.Run qualified as Run
import Merkavah.Word (word)

-- | A copy of the agent as it is now, on a branch of this name, which is told the text and runs beside it. It answers with @tell@.
fork :: Me -> Mark -> Text -> IO ()
fork me name task = asMe me \ledger own -> Run.fork ledger own Nothing name task

-- | Stops a fork. Its branch stays.
endFork :: Me -> Mark -> IO ()
endFork me name = asMe me \ledger _ -> Run.end ledger name

-- | Somebody wants a fork of the branch from this event of it, and tells it this. Its name is 'nameOf' the question.
forkAsked :: Text -> Moment -> Ref -> Text -> Event
forkAsked by at from = newEvent ".fork-asked" ([("by", by), (".from", written from)] <> timed at)

-- | Makes the forks that are asked for on the branch. From an event that isn't on it there is none.
forking :: Mark -> Agent
forking branch = Agent \ledger -> do
    let Agent start = follow reader (ofKind ".fork-asked") (answer ledger) branch
    start ledger
  where
    answer ledger entry = case (linked ".from" entry, timeOf entry) of
        (Just from@(Ref hash), Just at) -> do
            its <- onBranch ledger branch (Kushim.query (Where "ref = ?" [SQLText hash]))
            pure (unless (null its) (void (forkTold at (told (fromMaybe "" (known "by" entry)) at entry.event.text) branch (Just from) (Mark (nameOf entry.ref)))))
        _ -> pure (pure ())

-- | Whether the branch was asked for a fork that 'forking' has yet to see to.
unanswered :: Mark -> Transaction mode Bool
unanswered branch = do
    done <- Kushim.lookup (readerMark branch reader)
    start <- Kushim.query (Kushim.newest 1 (ofKind ".began"))
    not . null <$> Kushim.query (foldMap Kushim.since (done <|> ((.ref) <$> listToMaybe start)) <> ofKind ".fork-asked")

reader :: Text
reader = "forks"

-- | The name of the agent that an event begins.
nameOf :: Ref -> Text
nameOf (Ref hash) = word (Ref hash) <> "-" <> word (Ref (Text.drop 4 hash))
