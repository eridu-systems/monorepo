-- | What a server answered, and the page that is in it.
module Merkavah.Web.Response (
    Response (..),
    Page (..),
    Failure (..),
    Stage (..),
    describe,
    pageOf,
    isScriptCheck,
    needsBrowser,
) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Web.HTML qualified as HTML
import Merkavah.Web.URL (URL, urlText)

-- | An answer. It is 'challenged' if the server says that it checks who asks.
data Response = Response {url :: URL, status :: Int, challenged :: Bool, contentType :: Maybe Text, body :: ByteString}

-- | A page as a reader gets it. The text is Markdown for HTML and for a PDF, whose pages are numbered in it, and as it is for other text; its images, videos and audio are embeds of their URLs in it, as is the page itself if it is an image.
data Page = Page
    { title :: Maybe Text
    , url :: URL
    -- ^ Where the last redirect led.
    , status :: Int
    , text :: Text
    }
    deriving (Eq, Show)

-- | Why there is no page, or no hits, and what was being tried.
data Failure = Failure {stage :: Stage, reason :: Text}
    deriving (Eq, Show)

data Stage = Direct | InBrowser | Searching
    deriving (Eq, Show)

-- | The failure in one line.
describe :: Failure -> Text
describe Failure{stage, reason} = tried <> ": " <> Text.unwords (Text.words reason)
  where
    tried = case stage of
        Direct -> "asked directly"
        InBrowser -> "in the browser"
        Searching -> "searching"

-- | The page in the response, or why it holds none that can be read.
pageOf :: Response -> Either Text Page
pageOf response = case mediaType response of
    Nothing -> either (const (Left "an untyped file, neither text nor an image")) plain (Text.Encoding.decodeUtf8' response.body)
    Just (kind, charset)
        | kind `elem` htmlTypes ->
            let HTML.Document{title, text} = HTML.pageMarkdown (decode charset response.body) (urlText response.url)
             in if
                    | response.challenged || any isCheck title -> Left "a check that a person is asking"
                    | Text.null text -> Left "a page with no text"
                    | otherwise -> Right Page{title, url = response.url, status = response.status, text}
        | "image/" `Text.isPrefixOf` kind -> plain ("![](" <> urlText response.url <> ")")
        | isText kind -> plain (decode charset response.body)
        | otherwise -> Left (kind <> ", neither text nor an image")
  where
    plain text = Right Page{title = Nothing, url = response.url, status = response.status, text}
    isCheck title = isScriptCheck title || "Prove your humanity" `Text.isInfixOf` title
    isText kind = "text/" `Text.isPrefixOf` kind || kind == "application/javascript" || "application/" `Text.isPrefixOf` kind && any (`Text.isSuffixOf` kind) ["json", "xml"]

-- | Whether the title is that of a page that lets a browser through once its script has run.
isScriptCheck :: Text -> Bool
isScriptCheck title = any (`Text.isInfixOf` title) ["Just a moment...", "Making sure you're not a bot"]

-- | Whether a browser may get a page where a program got this response, whose 'pageOf' is that.
needsBrowser :: Response -> Either Text Page -> Bool
needsBrowser response page = maybe False ((`elem` htmlTypes) . fst) (mediaType response) && (response.status `elem` [403, 429, 503] || isLeft page)

htmlTypes :: [Text]
htmlTypes = ["text/html", "application/xhtml+xml"]

mediaType :: Response -> Maybe (Text, Maybe Text)
mediaType response = split <$> response.contentType
  where
    split header =
        let (kind, rest) = Text.breakOn ";" header
            parameters = map Text.strip (Text.splitOn ";" (Text.drop 1 rest))
         in (Text.toLower (Text.strip kind), Text.dropAround (== '"') <$> listToMaybe (mapMaybe (Text.stripPrefix "charset=" . Text.toLower) parameters))

decode :: Maybe Text -> ByteString -> Text
decode charset
    | charset `elem` map Just ["iso-8859-1", "latin1", "windows-1252", "us-ascii"] = Text.Encoding.decodeLatin1
    | otherwise = Text.Encoding.decodeUtf8Lenient
