-- | Whether a worker does nothing, as its ledger shows it.
module Silence (Silence (..), silence) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Kushim (Entry (..), Mark (..), Mode (..), Transaction, Where (..), ofKind)
import Kushim qualified
import Merkavah.Event
import Merkavah.Inference (Call (..))
import Merkavah.Moment (Moment, instant)
import Merkavah.Refusals (Refusals (..), refusals)
import Merkavah.Standing (Doing (Waiting), Standing (..), standing)
import Tasks (opening)

-- | Why nothing comes of a worker.
data Silence
    = -- | When something last happened, or was last answered, and what is waited for since.
      Silence {since :: Moment, awaited :: Text}
    | -- | Its next request is held back since then, for this.
      Held {since :: Moment, awaited :: Text}
    deriving (Eq, Show)

-- | What holds the worker or one of its forks back, that its model doesn't answer it or a fold, or the silence at the time, if it is longer than this. What the model says has no time of its own, so an answer counts from its request until it ends.
silence :: NominalDiffTime -> UTCTime -> Transaction RO (Maybe Silence)
silence patience time = do
    newest <- Kushim.query (Kushim.newest 1 (Where "header ->> '$.at' IS NOT NULL" []))
    silent <- traverse (\since -> Silence since <$> awaiting) (find ((> patience) . diffUTCTime time . instant) (mapMaybe timeOf newest))
    refused <- map (\one -> Silence one.since ("Its model doesn't answer, however often it is asked: " <> one.why)) <$> refusals time
    -- a reader's mark is no branch
    ends <- Map.filterWithKey (\branch _ -> not (Text.elem '/' branch.name)) <$> Kushim.marks
    -- these look at a branch each, so they come last
    agents <- traverse (standing (const False)) (Map.elems ends)
    pure (listToMaybe [Held since what | Just Standing{doing = Waiting since what} <- agents] <|> listToMaybe refused <|> silent)

-- | What the agents of the ledger wait for.
awaiting :: Transaction RO Text
awaiting = do
    calls <- without "result" ".call" "call"
    requests <- without ".answered" ".request" ".request"
    pure case map called calls <> map asked' requests of
        [] -> "Its ledger shows nothing that it waits for."
        waits -> "It waits for " <> Text.intercalate ", and " waits <> "."
  where
    without end field kind = do
        ended' <- Set.fromList . mapMaybe (linked field) <$> Kushim.query (ofKind end)
        filter ((`Set.notMember` ended') . (.ref)) <$> Kushim.query (ofKind kind)
    called entry = "the result of a call, " <> Text.show (opening (codeOf entry))
    asked' entry = "the answer to a request to " <> fromMaybe "its model" (known "model" entry)
    codeOf entry = case (.arguments) <$> callIn entry of
        Just (Object fields) | Just (String code) <- KeyMap.lookup "code" fields -> code
        _ -> entry.event.text
