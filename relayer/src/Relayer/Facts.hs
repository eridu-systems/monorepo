-- | What is known of a model at one account without asking it: list prices, limits and effort levels, as the accounts file states them, and the tokens of a response and what they cost or weigh.
--
-- Meant to be imported qualified, as @Facts@.
module Relayer.Facts (
    Prices (..),
    Facts (..),
    none,
    Usage (..),
    usageOf,
    cost,
    weight,
) where

import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Maybe qualified as Maybe
import Data.Text (Text)

-- | List prices in dollars per million tokens.
data Prices = Prices {input :: Double, output :: Double, cacheWrite :: Double, cacheRead :: Double}
    deriving (Eq, Show)

instance Aeson.FromJSON Prices where
    parseJSON = Aeson.withObject "prices" \prices ->
        Prices <$> prices .: "input" <*> prices .: "output" <*> prices .: "cacheWrite" <*> prices .: "cacheRead"

-- | The facts of a model at an account. @slug@ is the model's name for the account's CLI, where it isn't the request's (Antigravity's names for the Claude models). @cacheTtl@ is in seconds.
data Facts = Facts
    { slug :: Maybe Text
    , prices :: Maybe Prices
    , contextWindow :: Maybe Int
    , maxOutput :: Maybe Int
    , cacheTtl :: Maybe Int
    , efforts :: [Text]
    }
    deriving (Eq, Show)

instance Aeson.FromJSON Facts where
    parseJSON = Aeson.withObject "model" \facts ->
        Facts <$> facts .:? "slug" <*> facts .:? "prices" <*> facts .:? "contextWindow" <*> facts .:? "maxOutput" <*> facts .:? "cacheTtl" <*> facts .:? "efforts" .!= []

-- | Nothing known.
none :: Facts
none = Facts{slug = Nothing, prices = Nothing, contextWindow = Nothing, maxOutput = Nothing, cacheTtl = Nothing, efforts = []}

-- | The tokens of a response, by what the API bills them as, and the dollars it cost, if the API says so.
data Usage = Usage {input :: Double, cacheWrite :: Double, cacheRead :: Double, output :: Double, dollars :: Maybe Double}
    deriving (Eq, Show)

-- | The usage that an API's @usage@ object states; what it lacks is none.
usageOf :: Aeson.Value -> Usage
usageOf = \case
    Aeson.Object usage ->
        Usage
            { input = count "input_tokens" usage
            , cacheWrite = count "cache_creation_input_tokens" usage
            , cacheRead = count "cache_read_input_tokens" usage
            , output = count "output_tokens" usage
            , dollars = number "cost" usage
            }
    _ -> Usage 0 0 0 0 Nothing
  where
    count name = Maybe.fromMaybe 0 . number name
    number name usage = case Aeson.KeyMap.lookup (Aeson.Key.fromText name) usage of
        Just (Aeson.Number stated) -> Just (realToFrac stated)
        _ -> Nothing

-- | What the usage costs at the prices, in dollars.
cost :: Prices -> Usage -> Double
cost prices usage = (prices.input * usage.input + prices.cacheWrite * usage.cacheWrite + prices.cacheRead * usage.cacheRead + prices.output * usage.output) / 1e6

-- | The tokens that count against an account's window: a read of the cache counts a tenth of a token that is written or sent.
weight :: Usage -> Double
weight usage = usage.input + usage.cacheWrite + usage.output + 0.1 * usage.cacheRead
