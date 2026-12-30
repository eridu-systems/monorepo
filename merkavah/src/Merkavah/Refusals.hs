-- | Which agents of a ledger ask their model again and again and get no answer, for somebody to be told of it.
module Merkavah.Refusals (Refusals (..), refusals) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, diffUTCTime)
import Kushim (Entry (..), Event (..), Mark (..), Mode (..), Ref, Transaction, ofKind)
import Kushim qualified
import Merkavah.Event
import Merkavah.Memory.Folding (isFoldBranch)
import Merkavah.Moment (Moment, instant)

-- | The branch, an agent's or that of a fold, since when its model hasn't answered, and the last reason.
data Refusals = Refusals {branch :: Mark, since :: Moment, why :: Text}
    deriving (Eq, Show)

-- | Those that go on at the time, and have for ten minutes. A branch on which the last was a day ago was given up.
refusals :: UTCTime -> Transaction RO [Refusals]
refusals time = do
    -- a reader's mark is no branch
    ends <- Map.filterWithKey (\mark _ -> isFoldBranch mark || not (Text.elem '/' mark.name)) <$> Kushim.marks
    catMaybes <$> traverse (uncurry (refusalsOn time)) (Map.toList ends)

refusalsOn :: UTCTime -> Mark -> Ref -> Transaction RO (Maybe Refusals)
refusalsOn time branch end = do
    newest <- Kushim.get end
    -- most folds are written, and need no look at their branch
    if isAnswer newest
        then pure Nothing
        else do
            Kushim.at end
            start <- Kushim.query (Kushim.newest 1 (ofKind ".began"))
            let own = foldMap (Kushim.since . (.ref)) start
            over <- Kushim.query (Kushim.newest 1 (own <> ofKind ".ended"))
            answer <- Kushim.query (Kushim.newest 1 (own <> ofKind ".answered" <> Kushim.Where "header ->> '$.ending' NOT IN ('BrokeOff', 'Rejected')" []))
            after <- Kushim.query (own <> foldMap (Kushim.since . (.ref)) answer <> ofKinds (".failed" : ".answered" : ".thinking" : outputKinds))
            pure case NonEmpty.nonEmpty [(at, entry) | entry <- after, isRefusal entry, Just at <- [timeOf entry]] of
                Just ((first, _) :| others)
                    | (latest, entry) : _ <- reverse others
                    , null over
                    , fmap (.ref) (listToMaybe (reverse after)) == Just entry.ref
                    , ago first >= 10 * 60
                    , ago latest < 24 * 60 * 60 ->
                        Just Refusals{branch, since = first, why = entry.event.text}
                _ -> Nothing
  where
    ago at = time `diffUTCTime` instant at
    isRefusal entry = entry.event.kind `elem` [".failed", ".answered"]
    isAnswer entry = case endingOf entry of
        Just (Stopped _) -> True
        _ -> False
