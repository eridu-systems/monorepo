-- | What an agent can find of an event: what was said, read or done, and its memories.
module Merkavah.Memory.Passage (Passage (..), Role (..), passageOf, momentOf, speaking) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ref (..), Where (..))
import Merkavah.Discord.Name (nameOf)
import Merkavah.Event
import Merkavah.Inference (Call (..))
import Merkavah.Moment (Moment)
import Merkavah.Word (word)

data Passage = Passage
    { name :: Text
    -- ^ Ten letters, the first five of which are the name that its header has.
    , before :: Maybe Text
    -- ^ The name that it had in Merkavah 2, or before its ledger was converted.
    , what :: Text
    , about :: Map Text Text
    , text :: Text
    , role :: Role
    }

-- | A call and its answer have the same key.
data Role = Calls Text | Answers Text | Alone

-- | The events that may have a passage.
speaking :: Where
speaking = Where "kind NOT LIKE '.%' AND kind NOT IN ('thought', 'part', 'running', 'note')" []

passageOf :: Entry -> Maybe Passage
passageOf entry
    | isHidden entry || Text.null text = Nothing
    | otherwise = Just Passage{name = longName ref, before = known ".was" entry, what = kind, about = Map.filterWithKey (\field _ -> not ("." `Text.isPrefixOf` field)) entry.event.header, text, role}
  where
    kind = entry.event.kind
    Ref own = entry.ref
    ref = case Haskcord.happening entry.event of
        Just this@Haskcord.Event{what = Haskcord.Said{}} -> nameOf this.message
        _ -> fromMaybe entry.ref (linked ".name" entry)
    text = maybe (textOf entry) (argumentsIn . (.arguments)) (callIn entry)
    role = case (kind, linked ".call" entry) of
        ("call", _) -> Calls own
        ("result", Just (Ref call)) -> Answers call
        _ -> Alone

-- | The arguments of a call as they are read: one that has a text alone, but for flags, as that.
argumentsIn :: Value -> Text
argumentsIn = \case
    Object fields | [(_, String only)] <- filter (not . isFlag . snd) (KeyMap.toList fields) -> only
    arguments -> Lazy.toStrict (encodeToLazyText arguments)
  where
    isFlag = \case
        Bool _ -> True
        _ -> False

longName :: Ref -> Text
longName ref@(Ref hash) = word ref <> "-" <> word (Ref (Text.drop 4 hash))

-- | When it happened, if it says so.
momentOf :: Entry -> Maybe Moment
momentOf = timeOf
