-- | Pages as Chromium draws them. Each gets a Chromium of its own, which ends with it, driven through a pipe (the DevTools protocol), so that nothing else can reach it.
module Merkavah.Web.Chromium (
    Chromium (..),
    render,
    picture,
    Rendered (..),
) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Except qualified as Except
import Data.Aeson (FromJSON, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor (first)
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Merkavah.DevTools (Chromium (..), DevTools, withDevTools)
import Merkavah.DevTools qualified as DevTools
import Merkavah.Web.Rendered (Pass (..), Rendered (..))
import Merkavah.Web.Response (isScriptCheck)
import Merkavah.Web.URL (URL, urlText)
import System.IO.Temp qualified as Temp
import System.Timeout qualified as Timeout

-- | The page of the URL once it has loaded, is no check of who asks and has text that has stopped changing, or as it is after 20 seconds; or why there is none. Its scripts, styles and drawings, which are most of some pages, are left out. If there is JavaScript for unfolding the page, which says whether it did anything, that is run every second until it did nothing, for 40 seconds at most.
render :: Chromium -> Maybe Text -> URL -> IO (Either Text Rendered)
render chromium unfolding url = within (maybe 28_000_000 (const 72_000_000) unfolding) chromium (draw unfolding url)

-- | A PNG of the top of the page, once it has loaded and its text has stopped changing.
picture :: Chromium -> URL -> IO (Either Text ByteString)
picture chromium url = within 28_000_000 chromium \devTools -> Except.runExceptT do
    page <- opened devTools
    _ <- ask devTools (Just page) "Emulation.setDeviceMetricsOverride" ["width" .= (900 :: Int), "height" .= (700 :: Int), "deviceScaleFactor" .= (2 :: Int), "mobile" .= False]
    led devTools page (.loaded) url
    encoded <- result "data" =<< ask devTools (Just page) "Page.captureScreenshot" ["format" .= ("png" :: Text)]
    Except.except (first Text.pack (Encoding.convertFromBase Encoding.Base64 (encodeUtf8 encoded)))

-- | Runs the action with a Chromium of its own, for so many microseconds at most.
within :: Int -> Chromium -> (DevTools -> IO (Either Text a)) -> IO (Either Text a)
within time chromium action =
    Timeout.timeout time (Exception.try (Temp.withSystemTempDirectory "merkavah-page" \profile -> withDevTools chromium profile (const (pure ())) action)) >>= \case
        Nothing -> pure (Left "Chromium is stuck on it")
        Just (Left failure) -> pure (Left (Text.pack (Exception.displayException (failure :: Exception.IOException))))
        Just (Right drawn) -> pure drawn

-- | What a page looks like from outside: whether it has loaded, its title and the length of its text.
data Look = Look {loaded :: Bool, title :: Text, characters :: Int}
    deriving (Eq, Generic, FromJSON)

data Drawn = Drawn {url :: Text, status :: Int, html :: Text}
    deriving (Generic, FromJSON)

draw :: Maybe Text -> URL -> DevTools -> IO (Either Text Rendered)
draw unfolding url devTools = Except.runExceptT do
    agent <- Text.replace "Headless" "" <$> (result "userAgent" =<< ask devTools Nothing "Browser.getVersion" [])
    page <- opened devTools
    -- Sites refuse a browser that says it is headless.
    _ <- ask devTools (Just page) "Network.setUserAgentOverride" ["userAgent" .= agent]
    led devTools page readable url
    Trans.lift (mapM_ (unfolded . soon . evaluate devTools page) unfolding)
    Drawn{url = address, status, html} <- evaluate devTools page "({url: location.href, status: performance.getEntriesByType('navigation')[0]?.responseStatus || 200, html: (document.querySelectorAll('script, style, svg').forEach(element => element.remove()), document.documentElement.outerHTML)})"
    cookies <- result "cookies" =<< ask devTools (Just page) "Network.getCookies" []
    pure Rendered{url = address, status, html, pass = Pass{userAgent = agent, cookies}}
  where
    readable Look{loaded, title, characters} = loaded && characters > 0 && not (isScriptCheck title)

-- | The session of a new, empty page.
opened :: DevTools -> Except.ExceptT Text IO Text
opened devTools = do
    target <- result @Text "targetId" =<< ask devTools Nothing "Target.createTarget" ["url" .= ("about:blank" :: Text)]
    result "sessionId" =<< ask devTools Nothing "Target.attachToTarget" ["targetId" .= target, "flatten" .= True]

-- | Leads the page to the URL, and waits until it has settled and is as wanted, or for 20 seconds.
led :: DevTools -> Text -> (Look -> Bool) -> URL -> Except.ExceptT Text IO ()
led devTools page wanted url = do
    navigated <- ask devTools (Just page) "Page.navigate" ["url" .= urlText url]
    mapM_ Except.throwE (Aeson.Types.parseMaybe (Aeson.withObject "navigation" (.: "errorText")) navigated)
    start <- Trans.lift getMonotonicTime
    Trans.lift (settled wanted (soon (evaluate devTools page look)) (start + 20) 0 Nothing)
  where
    look = "({loaded: document.readyState == 'complete', title: document.title, characters: document.body ? document.body.innerText.trim().length : 0})"

ask :: DevTools -> Maybe Text -> Text -> [Aeson.Types.Pair] -> Except.ExceptT Text IO Aeson.Value
ask devTools session method = Except.ExceptT . DevTools.ask devTools session method

-- | Nothing after three seconds, as a page that is being left may never answer.
soon :: Except.ExceptT Text IO a -> IO (Maybe a)
soon asked = either (const Nothing) Just . Monad.join . maybe (Left "") Right <$> Timeout.timeout 3_000_000 (Except.runExceptT asked)

result :: (FromJSON value) => Aeson.Key -> Aeson.Value -> Except.ExceptT Text IO value
result name = Except.except . DevTools.result name

evaluate :: (FromJSON value) => DevTools -> Text -> Text -> Except.ExceptT Text IO value
evaluate devTools page expression = result "value" =<< result "result" =<< ask devTools (Just page) "Runtime.evaluate" ["expression" .= expression, "returnByValue" .= True]

-- | Repeats the action every second until it says that it did nothing, for 40 seconds at most.
unfolded :: IO (Maybe Bool) -> IO ()
unfolded unfold = getMonotonicTime >>= again
  where
    again start = do
        did <- unfold
        Monad.unless (did == Just False) do
            Concurrent.threadDelay 1_000_000
            now <- getMonotonicTime
            Monad.when (now < start + 40) (again start)

-- | Returns once three looks in a row, a quarter of a second apart, are the same and as wanted, or at the time. A look at a page that is being left fails.
settled :: (Look -> Bool) -> IO (Maybe Look) -> Double -> Int -> Maybe Look -> IO ()
settled wanted look end same before = do
    Concurrent.threadDelay 250_000
    seen <- look
    now <- getMonotonicTime
    let still = if seen == before && any wanted seen then same + 1 else 0
    Monad.unless (still == 2 || now > end) (settled wanted look end still seen)
