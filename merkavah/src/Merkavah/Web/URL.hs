-- | The addresses that can be fetched.
module Merkavah.Web.URL (
    URL,
    parseURL,
    urlText,
    hostOf,
    segmentsOf,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Network.HTTP.Client qualified as HTTP

-- | An @http@ or @https@ URL.
newtype URL = URL Text
    deriving (Eq, Ord, Show)

-- | The URL that a text is.
parseURL :: Text -> Maybe URL
parseURL text
    | any (`Text.isPrefixOf` Text.toLower text) ["http://", "https://"] = URL text <$ HTTP.parseRequest (Text.unpack text)
    | otherwise = Nothing

urlText :: URL -> Text
urlText (URL text) = text

-- | The host it names, in small letters.
hostOf :: URL -> Text
hostOf = foldMap (Text.toLower . Text.Encoding.decodeUtf8Lenient . HTTP.host) . requestOf

-- | The parts of its path that aren't empty.
segmentsOf :: URL -> [Text]
segmentsOf = foldMap (filter (not . Text.null) . Text.splitOn "/" . Text.Encoding.decodeUtf8Lenient . HTTP.path) . requestOf

requestOf :: URL -> Maybe HTTP.Request
requestOf (URL text) = HTTP.parseRequest (Text.unpack text)
