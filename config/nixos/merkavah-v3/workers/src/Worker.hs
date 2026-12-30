-- | An agent that does one thing for whoever runs it.
module Worker (work, Outcome (..)) where

import Control.Concurrent.Async (race)
import Control.Monad (guard)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Inference (Stop (Refused, Truncated))
import Merkavah.Projection (lastRequest)
import Merkavah.Run (withForks)
import Merkavah.Tool (unfinished)

data Outcome
    = Said Text
    | -- | It asked this ('Merkavah.Talk.ask') since it was last told something, or it can't go on by itself.
      Asked Text
    deriving (Eq, Show)

-- | Runs the agent on the branch until it and its forks have nothing left to do, and gives what it said last. One that was stopped goes on where it was.
work :: Ledger -> Mark -> (Mark -> Agent) -> IO Outcome
work ledger branch agent = do
    let Agent start = withForks agent branch
    race (start ledger) (snd <$> waiting) >>= either (\_ -> ioError (userError "it was ended")) pure
  where
    waiting = Kushim.transact ledger do
        resting <- forksRest branch
        words' <- Kushim.lookup branch >>= mapM_ Kushim.at >> conclusion
        maybe Kushim.retry (pure . (resting,)) (words' <* guard resting)

-- | Whether every fork of the branch, and of those, has nothing left to do.
forksRest :: Mark -> Transaction RO Bool
forksRest branch = do
    Kushim.lookup branch >>= mapM_ Kushim.at
    start <- Kushim.query (Kushim.newest 1 (ofKind ".began"))
    forks <- Kushim.query (foldMap (Kushim.since . (.ref)) start <> ofKind ".forked")
    and <$> traverse (rests . Mark) (mapMaybe (known "branch") forks)
  where
    rests fork = do
        Kushim.lookup fork >>= mapM_ Kushim.at
        start <- Kushim.query (Kushim.newest 1 (ofKind ".began"))
        end <- Kushim.query (foldMap (Kushim.since . (.ref)) start <> ofKind ".ended")
        concluded <- isJust <$> conclusion
        if not (null end) then pure True else (concluded &&) <$> forksRest fork

-- | What the last answer said, if nothing comes after it by itself.
conclusion :: Transaction RO (Maybe Outcome)
conclusion =
    lastRequest >>= \case
        Nothing -> pure Nothing
        Just request' -> do
            ends <- Kushim.query (Kushim.links ".request" request'.ref <> ofKind ".answered")
            outputs <- Kushim.query (Kushim.links ".request" request'.ref <> ofKinds outputKinds)
            woken' <- Kushim.query (Kushim.oldest 1 (Kushim.since request'.ref <> ofKind ".woken"))
            open <- unfinished
            told' <- Kushim.query (Kushim.newest 1 (ofKind "told"))
            questions <- Kushim.query (foldMap (Kushim.since . (.ref)) told' <> ofKind ".asked")
            let concluding text = if null questions then Said text else Asked (Text.intercalate "\n\n" (map (.event.text) questions))
            pure do
                ending <- listToMaybe ends >>= endingOf
                guard (null woken' && null open && all ((/= "call") . (.event.kind)) outputs)
                case ending of
                    Stopped Truncated -> Nothing
                    Stopped Refused -> Just (Asked "The provider's filter stopped my answer.")
                    Stopped _ -> Just (concluding (Text.intercalate "\n\n" [entry.event.text | entry <- outputs, entry.event.kind == "said"]))
                    Rejected why | known ".keep" request' == Just "0" -> Just (Said ("My model doesn't take the request: " <> why))
                    _ -> Nothing
