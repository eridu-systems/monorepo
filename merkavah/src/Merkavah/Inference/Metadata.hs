-- | What is known of a model besides its name: its context window, the most it writes in a reply, the efforts it takes and how its prompt cache is priced. Each is a fact the model's endpoint, OpenRouter's list or the backend itself may or may not state: nothing here is kept in a table, and what no source says is unknown ('Nothing').
--
-- Meant to be imported qualified, as @Metadata@.
module Merkavah.Inference.Metadata (
    Metadata (..),
    CachePricing (..),
    effortsNamed,
    windowStatedBy,
) where

import Control.Applicative ((<|>))
import Data.Foldable qualified as Foldable
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time qualified as Time
import Merkavah.Inference.Request qualified as Request
import Text.Read qualified as Read
import Text.Regex.TDFA ((=~))

-- | A model's prompt cache: how long an entry lives, and what writing and reading it cost, as multiples of the input's price.
data CachePricing = CachePricing
    { timeToLive :: Time.NominalDiffTime
    , writeMultiplier :: Rational
    , readMultiplier :: Rational
    }
    deriving (Eq, Show)

-- | The facts of a model. Combining two takes each fact from the first that knows it, so @backend <> endpoint <> openRouter@ is the order of trust.
data Metadata = Metadata
    { window :: Maybe Int
    -- ^ The tokens the context holds, for a session's input and what the model writes together.
    , maxOutput :: Maybe Int
    -- ^ The most tokens of one reply.
    , efforts :: Maybe (Set.Set Request.Effort)
    -- ^ A source that lists none, or lists only what 'Request.Effort' has no word for, leaves this unknown, which means that any effort is sent and a refusal is believed.
    , cachePricing :: Maybe CachePricing
    }
    deriving (Eq, Show)

instance Semigroup Metadata where
    first <> second =
        Metadata
            { window = first.window <|> second.window
            , maxOutput = first.maxOutput <|> second.maxOutput
            , efforts = first.efforts <|> second.efforts
            , cachePricing = first.cachePricing <|> second.cachePricing
            }

instance Monoid Metadata where
    mempty = Metadata{window = Nothing, maxOutput = Nothing, efforts = Nothing, cachePricing = Nothing}

-- | The efforts that the names stand for, as the APIs spell them (@xhigh@); the names they have that 'Request.Effort' hasn't (@minimal@) stand for none, and no efforts at all is unknown.
effortsNamed :: [Text.Text] -> Maybe (Set.Set Request.Effort)
effortsNamed names = if Set.null efforts then Nothing else Just efforts
  where
    efforts = Set.fromList [effort | effort <- [minBound .. maxBound], Text.toLower (Text.pack (show effort)) `elem` names]

-- | The limit that a backend's refusal of a prompt as too long states, in the words of the APIs that do: Anthropic's (@prompt is too long: 215000 tokens > 200000 maximum@), OpenAI's, OpenRouter's and vLLM's (@maximum context length is 128000 tokens@), llama-server's (@exceeds the available context size (n_ctx = 4096)@) and Gemini's (@exceeds the maximum number of tokens allowed (1048576)@).
windowStatedBy :: Text.Text -> Maybe Int
windowStatedBy refusal = Foldable.asum (numberAfter <$> patterns)
  where
    lowered = Text.unpack (Text.toLower refusal)
    numberAfter :: String -> Maybe Int
    numberAfter pattern = case lowered =~ pattern :: (String, String, String, [String]) of
        (_, _ : _, _, groups@(_ : _)) -> Read.readMaybe (last groups)
        _ -> Nothing
    patterns =
        [ "prompt is too long: [0-9]+ tokens > ([0-9]+) maximum"
        , "maximum context length is ([0-9]+)"
        , "available context size \\((n_ctx = )?([0-9]+)"
        , "maximum number of tokens allowed \\(([0-9]+)\\)"
        ]
