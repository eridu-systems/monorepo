-- | What the model sees.
module Merkavah.Projection (Projection, lastRequest, Session (..), previousRequest, counted) where

import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Mode (..), Ref, Transaction, ofKind, refsIn)
import Kushim qualified
import Merkavah.Event
import Merkavah.Inference (Effort (Medium), Tool, Usage (..))
import Merkavah.Moment (Moment)
import Text.Read (readMaybe)

-- | The events of the branch that a request shows, given those that the last one did.
--
-- It gives those again, with what is new after them, so that the model's cache has them. After none it starts afresh: that is how an agent's context is made anew once it is full.
type Projection = [Entry] -> Transaction RO [Entry]

lastRequest :: Transaction RO (Maybe Entry)
lastRequest = listToMaybe <$> Kushim.query (Kushim.newest 1 (ofKind ".request"))

-- | The last request on the branch, whole: the events that it showed, and how many of them were there when its context was last made anew, from some place on.
data Session = Session {last :: Ref, model :: Text, tools :: [Tool], toolRefs :: [Ref], effort :: Effort, at :: Maybe Moment, shown :: [Entry], base :: Int}

previousRequest :: Transaction RO (Maybe Session)
previousRequest =
    listToMaybe <$> Kushim.query (Kushim.newest 1 (ofKind ".request" <> Kushim.field ".keep" "0")) >>= \case
        Nothing -> pure Nothing
        Just start -> do
            later <- Kushim.query (Kushim.since start.ref <> ofKind ".request")
            let requests = start : later
                latest = foldl (\_ entry -> entry) start later
                (refs, base) = foldl showing ([], 0) requests
                toolRefs = foldMap refsIn (known ".tools" latest)
            shown <- traverse Kushim.get refs
            tools <- mapMaybe toolIn <$> traverse Kushim.get toolRefs
            pure (Just Session{last = latest.ref, model = fromMaybe "" (known "model" latest), tools, toolRefs, effort = fromMaybe Medium (known "effort" latest >>= readMaybe . Text.unpack), at = timeOf latest, shown, base})
  where
    showing (refs, base) entry =
        let keep = keptIn entry
            now = take keep refs <> refsIn entry.event.text
         in (now, if keep < length refs || null refs then length now else base)
    keptIn :: Entry -> Int
    keptIn entry = fromMaybe 0 (known ".keep" entry >>= readMaybe . Text.unpack)

-- | The tokens of the request and its answer, if the API counted them.
counted :: Ref -> Transaction RO (Maybe Int)
counted request' = do
    ends <- Kushim.query (ofKind ".answered" <> Kushim.links ".request" request')
    pure (listToMaybe [usage.input + usage.cacheRead + usage.cacheWrite + usage.output | Just usage <- map usageOf ends])
