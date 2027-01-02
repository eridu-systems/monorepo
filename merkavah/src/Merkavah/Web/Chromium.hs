-- | Pages as Chromium draws them. Each gets a Chromium of its own, which ends with it, driven through a pipe (the DevTools protocol), so that nothing else can reach it.
module Merkavah.Web.Chromium (
    Chromium (..),
    render,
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
import Data.Text (Text)
import Data.Text qualified as Text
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
render chromium unfolding url =
    Timeout.timeout (maybe 28_000_000 (const 72_000_000) unfolding) (Exception.try (Temp.withSystemTempDirectory "merkavah-page" \profile -> withDevTools chromium profile (const (pure ())) (draw unfolding url))) >>= \case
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
    agent <- Text.replace "Headless" "" <$> (result "userAgent" =<< ask Nothing "Browser.getVersion" [])
    target <- result @Text "targetId" =<< ask Nothing "Target.createTarget" ["url" .= ("about:blank" :: Text)]
    page <- result "sessionId" =<< ask Nothing "Target.attachToTarget" ["targetId" .= target, "flatten" .= True]
    -- Sites refuse a browser that says it is headless.
    _ <- ask (Just page) "Network.setUserAgentOverride" ["userAgent" .= agent]
    navigated <- ask (Just page) "Page.navigate" ["url" .= urlText url]
    mapM_ Except.throwE (Aeson.Types.parseMaybe (Aeson.withObject "navigation" (.: "errorText")) navigated)
    start <- Trans.lift getMonotonicTime
    Trans.lift (settled (soon (evaluate page look)) (start + 20) 0 Nothing)
    Trans.lift (mapM_ (unfolded . soon . evaluate page) unfolding)
    Drawn{url = led, status, html} <- evaluate page "({url: location.href, status: performance.getEntriesByType('navigation')[0]?.responseStatus || 200, html: (document.querySelectorAll('script, style, svg').forEach(element => element.remove()), document.documentElement.outerHTML)})"
    cookies <- result "cookies" =<< ask (Just page) "Network.getCookies" []
    pure Rendered{url = led, status, html, pass = Pass{userAgent = agent, cookies}}
  where
    ask session method = Except.ExceptT . DevTools.ask devTools session method
    -- A page that is being left may never answer.
    soon asked = either (const Nothing) Just . Monad.join . maybe (Left "") Right <$> Timeout.timeout 3_000_000 (Except.runExceptT asked)
    result :: (FromJSON value) => Aeson.Key -> Aeson.Value -> Except.ExceptT Text IO value
    result name = Except.except . DevTools.result name
    look = "({loaded: document.readyState == 'complete', title: document.title, characters: document.body ? document.body.innerText.trim().length : 0})"
    evaluate :: (FromJSON value) => Text -> Text -> Except.ExceptT Text IO value
    evaluate page expression = result "value" =<< result "result" =<< ask (Just page) "Runtime.evaluate" ["expression" .= expression, "returnByValue" .= True]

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

-- | Returns once three looks in a row, a quarter of a second apart, are the same and of a page to read, or at the time. A look at a page that is being left fails.
settled :: IO (Maybe Look) -> Double -> Int -> Maybe Look -> IO ()
settled look end same before = do
    Concurrent.threadDelay 250_000
    seen <- look
    now <- getMonotonicTime
    let still = if seen == before && any readable seen then same + 1 else 0
    Monad.unless (still == 2 || now > end) (settled look end still seen)
  where
    readable Look{loaded, title, characters} = loaded && characters > 0 && not (isScriptCheck title)
