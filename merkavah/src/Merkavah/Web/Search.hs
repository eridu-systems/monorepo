-- | Searching the web.
module Merkavah.Web.Search (
    Engine (..),
    Hit (..),
    search,
) where

import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Merkavah.Web.HTTP (Answer (..), send)
import Merkavah.Web.Response (Failure (..), Stage (..))
import Merkavah.Web.URL (URL, parseURL)
import Network.HTTP.Client qualified as HTTP

-- | What answers a search.
data Engine
    = -- | The SearXNG at the base URL.
      SearXNG Text

-- | What a search says of a page.
data Hit = Hit
    { url :: URL
    , title :: Text
    , snippet :: Text
    , published :: Maybe Day
    -- ^ If the engine knows it.
    }
    deriving (Eq, Show)

-- | The pages that the engine finds for the query, best first, within 20 seconds. Finding none is a failure if an engine behind it refused.
search :: HTTP.Manager -> Engine -> Text -> IO (Either Failure [Hit])
search manager (SearXNG base) query = do
    answered <- send 20 manager (Text.dropWhileEnd (== '/') base <> "/search") (HTTP.setQueryString [("q", Just (Text.Encoding.encodeUtf8 query)), ("format", Just "json")])
    pure (first (Failure Searching) (answered >>= hits))
  where
    hits answer
        | answer.status /= 200 = Left ("SearXNG answered " <> Text.pack (show answer.status))
        | otherwise = do
            Results{results, unresponsive} <- first Text.pack (Aeson.eitherDecodeStrict answer.body)
            case mapMaybe hit results of
                [] | not (null unresponsive) -> Left ("no results, and no answer from " <> Text.intercalate ", " [name <> " (" <> why <> ")" | (name, why) <- unresponsive])
                found -> Right found
    hit Result{title, url, content, publishedDate} = do
        parsed <- parseURL url
        Just Hit{url = parsed, title = Text.strip title, snippet = foldMap Text.strip content, published = publishedDate >>= iso8601ParseM . Text.unpack . Text.take 10}

-- | The results, and the engines that gave none, each with why.
data Results = Results {results :: [Result], unresponsive :: [(Text, Text)]}

data Result = Result {title :: Text, url :: Text, content :: Maybe Text, publishedDate :: Maybe Text}

instance Aeson.FromJSON Results where
    parseJSON = Aeson.withObject "results" \object -> Results <$> object .: "results" <*> object .:? "unresponsive_engines" .!= []

instance Aeson.FromJSON Result where
    parseJSON = Aeson.withObject "result" \object -> Result <$> object .: "title" <*> object .: "url" <*> object .:? "content" <*> object .:? "publishedDate"
