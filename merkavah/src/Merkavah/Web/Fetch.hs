-- | Fetching: directly first, and in the browser what that gets no page of, unless the site is known to want it otherwise.
module Merkavah.Web.Fetch (
    Browser,
    browserAt,
    fetch,
    Seconds (..),
    fetchWithin,
    picture,
) where

import Control.Exception (IOException, displayException, try)
import Data.Aeson qualified as Aeson
import Data.Bifunctor (bimap, first)
import Data.ByteString qualified as ByteString
import Data.Char qualified as Char
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time qualified as Time
import Data.Time.Clock.POSIX qualified as POSIX
import Merkavah.Viewing.PDF qualified as PDF
import Merkavah.Web.HTTP (Answer (..), send, socketManager)
import Merkavah.Web.Reddit qualified as Reddit
import Merkavah.Web.Rendered (Cookie (..), Pass (..), Rendered (..))
import Merkavah.Web.Response (Failure (..), Page (..), Response (..), Stage (..), describe, needsBrowser, pageOf)
import Merkavah.Web.Sites (Proof (..), Sites, Way (..), afterDrawing, forget, learn, wayTo)
import Merkavah.Web.URL (URL, hostOf, parseURL, urlText)
import Merkavah.Web.X qualified as X
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP.Types
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

-- | A running @merkavah-windows pages@, by the manager whose connections go to it.
newtype Browser = Browser HTTP.Manager

-- | The @merkavah-windows pages@ that listens on the Unix socket.
browserAt :: FilePath -> IO Browser
browserAt path = Browser <$> socketManager path

-- | The page of the URL, and what there was to learn of its site; an HTTP error is a page with its status. What refuses a program, or has no text before its scripts run, is drawn in the browser, if there is one: 'Merkavah.Web.Chromium.render' says how long that takes, and 'Merkavah.Web.Visits' how it waits. Reddit is only ever asked by the browser. X's posts and accounts are asked of FxTwitter first.
fetch :: HTTP.Manager -> Maybe Browser -> Sites -> URL -> IO (Either Failure Page, Sites -> Sites)
fetch = fetchWithin Seconds{direct = 20, browser = 150}

-- | How long each way of fetching may take.
data Seconds = Seconds {direct :: Int, browser :: Int}

fetchWithin :: Seconds -> HTTP.Manager -> Maybe Browser -> Sites -> URL -> IO (Either Failure Page, Sites -> Sites)
fetchWithin seconds manager browser sites url
    | Just running <- browser, Just address <- Reddit.addressOf url = (,id) . first (Failure InBrowser) . (>>= Reddit.pageIn address . fst) <$> inBrowser seconds.browser running address
    | otherwise = case X.sourceOf url of
        Nothing -> fromSite seconds manager browser sites url
        Just source -> X.read seconds.direct manager url source >>= either (const (fromSite seconds manager browser sites url)) (\page -> pure (Right page, id))

-- | The page as its own site gives it.
fromSite :: Seconds -> HTTP.Manager -> Maybe Browser -> Sites -> URL -> IO (Either Failure Page, Sites -> Sites)
fromSite seconds manager browser sites url = do
    way <- (\now -> wayTo now host sites) <$> Time.getCurrentTime
    case (browser, way) of
        (Nothing, _) -> (\asked -> (asked.page, id)) <$> direct way
        (Just running, Just Drawn) ->
            drawing way running >>= \case
                (Right page, learned) -> pure (Right page, learned)
                (Left reason, _) -> do
                    asked <- direct Nothing
                    pure (first (alsoInBrowser reason) asked.page, if asked.refused then id else forget host)
        (Just running, _) -> do
            asked <- direct way
            if asked.refused
                then do
                    (drawn, learned) <- drawing way running
                    pure (either (\reason -> first (alsoInBrowser reason) asked.page) Right drawn, learned)
                else do
                    now <- Time.getCurrentTime
                    pure (asked.page, case way of Just (With Untried pass) -> learn now host (With Proven pass); _ -> id)
  where
    host = hostOf url
    direct way = do
        answered <- directly seconds.direct manager (case way of Just (With _ pass) -> Just pass; _ -> Nothing) url
        got <- either (pure . Left) readable answered
        pure Asked{page = first (Failure Direct) got, refused = either (const True) (`needsBrowser` got) answered}
    drawing way running = do
        drawn <- inBrowser seconds.browser running url
        now <- Time.getCurrentTime
        let got = drawn >>= pageOf . fst
        pure (got, case drawn of Right (response, pass) | not (needsBrowser response got) -> learn now host (afterDrawing way pass); _ -> id)
    alsoInBrowser reason before = Failure{stage = InBrowser, reason = reason <> "; " <> describe before}

-- | The page in the response, also if that is a PDF, which 'PDF.pages' reads.
readable :: Response -> IO (Either Text Page)
readable response
    | "%PDF-" `ByteString.isPrefixOf` response.body = withSystemTempDirectory "fetched" \scratch -> do
        let path = scratch </> "file.pdf"
        ByteString.writeFile path response.body
        found <- either (\failure -> Left (Text.pack (displayException (failure :: IOException)))) id <$> try (PDF.pages path)
        pure (bimap ("a PDF that can't be read: " <>) (\pages -> Page{title = Nothing, url = response.url, status = response.status, text = PDF.together pages}) found)
    | otherwise = pure (pageOf response)

-- | What came of a direct request, and whether a browser may get more.
data Asked = Asked {page :: Either Failure Page, refused :: Bool}

directly :: Int -> HTTP.Manager -> Maybe Pass -> URL -> IO (Either Text Response)
directly seconds manager pass url = fmap response <$> send seconds manager (urlText url) \request -> request{HTTP.requestHeaders = chromeHeaders (maybe chrome (.userAgent) pass), HTTP.cookieJar = Just (HTTP.createCookieJar (foldMap (map cookie . (.cookies)) pass))}
  where
    response answer =
        Response
            { url = fromMaybe url (parseURL answer.url)
            , status = answer.status
            , challenged = lookup "cf-mitigated" answer.headers == Just "challenge"
            , contentType = Text.Encoding.decodeUtf8Lenient <$> lookup HTTP.Types.hContentType answer.headers
            , body = answer.body
            }

cookie :: Cookie -> HTTP.Cookie
cookie Cookie{name, value, domain, path, expires, secure} =
    HTTP.Cookie
        { cookie_name = Text.Encoding.encodeUtf8 name
        , cookie_value = Text.Encoding.encodeUtf8 value
        , cookie_expiry_time = POSIX.posixSecondsToUTCTime (if expires < 0 then 2 ^ (40 :: Int) else realToFrac expires)
        , cookie_domain = Text.Encoding.encodeUtf8 (fromMaybe domain (Text.stripPrefix "." domain))
        , cookie_path = Text.Encoding.encodeUtf8 path
        , cookie_creation_time = POSIX.posixSecondsToUTCTime 0
        , cookie_last_access_time = POSIX.posixSecondsToUTCTime 0
        , cookie_persistent = expires >= 0
        , cookie_host_only = not ("." `Text.isPrefixOf` domain)
        , cookie_secure_only = secure
        , cookie_http_only = False
        }

chrome :: Text
chrome = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36"

-- | What Chrome of the user agent sends with a URL typed into it. Sites refuse a request that says it is Chrome and lacks the rest.
chromeHeaders :: Text -> HTTP.Types.RequestHeaders
chromeHeaders userAgent =
    [ ("sec-ch-ua", Text.Encoding.encodeUtf8 ("\"Chromium\";v=\"" <> version <> "\", \"Google Chrome\";v=\"" <> version <> "\", \"Not/A)Brand\";v=\"24\""))
    , ("sec-ch-ua-mobile", "?0")
    , ("sec-ch-ua-platform", "\"Linux\"")
    , ("Upgrade-Insecure-Requests", "1")
    , ("User-Agent", Text.Encoding.encodeUtf8 userAgent)
    , ("Accept", "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,application/signed-exchange;v=b3;q=0.7")
    , ("Sec-Fetch-Site", "none")
    , ("Sec-Fetch-Mode", "navigate")
    , ("Sec-Fetch-User", "?1")
    , ("Sec-Fetch-Dest", "document")
    , ("Accept-Language", "en-US,en;q=0.9")
    ]
  where
    version = Text.takeWhile Char.isDigit (snd (Text.breakOnEnd "Chrome/" userAgent))

inBrowser :: Int -> Browser -> URL -> IO (Either Text (Response, Pass))
inBrowser seconds (Browser manager) url = do
    answered <- send seconds manager "http://localhost/" \request -> request{HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode (urlText url))}
    pure (answered >>= first Text.pack . Aeson.eitherDecodeStrict . (.body) >>= fmap response)
  where
    response :: Rendered -> (Response, Pass)
    response rendered =
        ( Response
            { url = fromMaybe url (parseURL rendered.url)
            , status = rendered.status
            , challenged = False
            , contentType = Just "text/html; charset=utf-8"
            , body = Text.Encoding.encodeUtf8 rendered.html
            }
        , rendered.pass
        )

-- | A PNG of what one sees of the page at first.
picture :: Browser -> URL -> IO (Either Text ByteString.ByteString)
picture (Browser manager) url = do
    answered <- send 60 manager "http://localhost/picture" \request -> request{HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode (urlText url))}
    pure (answered >>= \answer -> if answer.status == 200 then Right answer.body else Left (Text.Encoding.decodeUtf8Lenient answer.body))
