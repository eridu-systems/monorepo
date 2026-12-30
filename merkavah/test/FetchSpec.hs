-- | Fetching, against stand-ins for the web and for @merkavah-windows pages@.
module FetchSpec (tests) where

import Control.Concurrent qualified as Concurrent
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef qualified as IORef
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Web.Fetch (Seconds (..), browserAt, fetch, fetchWithin)
import Merkavah.Web.HTTP (socketManager)
import Merkavah.Web.Rendered (Cookie (..), Pass (..), Rendered (..))
import Merkavah.Web.Response (Failure (..), Page (..), Stage (..), describe)
import Merkavah.Web.URL (parseURL, urlText)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Site
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

site :: Text -> Wai.Response
site = \case
    "/page" -> html "A page" "<nav>Menu</nav><main><h1>Hello</h1><p>See <a href='/other_page'>the other</a>.</p></main>"
    "/redirect" -> replying HTTP.Types.status302 [("Location", "/page")] ""
    "/missing" -> replying HTTP.Types.status404 htmlType "<p>Not here</p>"
    "/latin1" -> Wai.responseLBS HTTP.Types.status200 [("Content-Type", "text/plain; charset=ISO-8859-1")] (ByteString.Lazy.fromStrict (ByteString.pack [0x63, 0x61, 0x66, 0xe9]))
    "/image" -> replying HTTP.Types.status200 [("Content-Type", "image/png")] "png"
    "/binary" -> replying HTTP.Types.status200 [("Content-Type", "application/octet-stream")] "\0\1"
    "/scripted" -> html "Scripted" "<script>render()</script>"
    "/refused" -> replying HTTP.Types.status403 htmlType "<p>Members only</p>"
    "/challenged" -> replying HTTP.Types.status403 (("cf-mitigated", "challenge") : htmlType) "<p>Enable JavaScript and cookies to continue</p>"
    "/checked" -> html "Just a moment..." "<p>Checking your browser</p>"
    path -> replying HTTP.Types.status404 [] path
  where
    htmlType = [("Content-Type", "text/html")]

-- | Fetches the path of the stand-in web, with a browser that answers so, and gives what the browser was asked for too.
fetching :: Either Text Rendered -> Text -> IO (Either Failure Page, [Text])
fetching drawn path = do
    asked <- IORef.newIORef []
    let browser request respond = do
            url <- Aeson.decode <$> Wai.consumeRequestBodyStrict request
            IORef.modifyIORef asked (<> foldMap pure url)
            respond (Wai.responseLBS HTTP.Types.status200 [] (Aeson.encode drawn))
    manager <- HTTP.newManager HTTP.defaultManagerSettings
    withSite site \base -> withSocket browser \socket -> do
        running <- browserAt socket
        page <- fst <$> fetch manager (Just running) mempty (parsed (base <> path))
        urls <- IORef.readIORef asked
        pure (page, map (Text.replace base "") urls)

alone :: Text -> IO (Either Failure Page)
alone path = do
    manager <- HTTP.newManager HTTP.defaultManagerSettings
    withSite site \base -> fst <$> fetch manager Nothing mempty (parsed (base <> path))

-- | A pass that "/passed" takes.
passed :: Pass
passed = Pass{userAgent = "Chrome/7", cookies = [Cookie{name = "pass", value = "1", domain = "127.0.0.1", path = "/", expires = -1, secure = False}]}

drawing :: Either Text Rendered
drawing = Right Rendered{url = "https://drawn.example/", status = 200, html = "<title>Drawn</title><p>By the browser</p>", pass = passed}

textOf :: Either Failure Page -> Either Text Text
textOf = either (Left . describe) (Right . (.text))

-- | The tests of 'fetch'.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "fetching"
        [ HUnit.testCase "a page has its title, its status, its main content as Markdown and the URL that the last redirect led to" do
            manager <- HTTP.newManager HTTP.defaultManagerSettings
            withSite site \base -> do
                let expected = Right Page{title = Just "A page", url = parsed (base <> "/page"), status = 200, text = "# Hello\n\nSee [the other](" <> base <> "/other_page)."}
                (fst <$> fetch manager Nothing mempty (parsed (base <> "/page"))) >>= (@?= expected)
                (fst <$> fetch manager Nothing mempty (parsed (base <> "/redirect"))) >>= (@?= expected)
        , HUnit.testCase "other text is read in its charset, an image is an embed of itself, an HTTP error is a page, and another file is a failure" do
            textOf <$> alone "/latin1" >>= (@?= Right "café")
            alone "/image" >>= either (HUnit.assertFailure . show) \page -> page.text @?= "![](" <> urlText page.url <> ")"
            alone "/missing" >>= either (HUnit.assertFailure . show) \page -> (page.status, page.text) @?= (404, "Not here")
            textOf <$> alone "/binary" >>= (@?= Left "asked directly: application/octet-stream, neither text nor an image")
        , HUnit.testCase "the browser draws what refuses a program or has no text without scripts, and nothing else" do
            mapM_ (\path -> fetching drawing path >>= \(page, asked) -> (textOf page, asked) @?= (Right "By the browser", [path])) ["/scripted", "/refused", "/challenged", "/checked"]
            mapM_ (\path -> fetching drawing path >>= \(_, asked) -> asked @?= []) ["/page", "/missing", "/image", "/binary"]
        , HUnit.testCase "a site that takes the browser's pass is asked directly with it, and one that doesn't goes to the browser first" do
            asked <- IORef.newIORef []
            let note who = IORef.modifyIORef asked (<> [who :: Text])
                web request respond = do
                    let cookie = lookup "Cookie" (Wai.requestHeaders request)
                    note ("direct" <> foldMap (" " <>) (Text.Encoding.decodeUtf8Lenient <$> cookie))
                    respond if Wai.rawPathInfo request == "/passed" && cookie == Just "pass=1" && lookup "User-Agent" (Wai.requestHeaders request) == Just "Chrome/7" then html "In" "Let in" else replying HTTP.Types.status403 [("Content-Type", "text/html")] "No"
                browser _ respond = note "browser" >> respond (Wai.responseLBS HTTP.Types.status200 [] (Aeson.encode (drawing :: Either Text Rendered)))
                thrice path = Warp.testWithApplication (pure web) \port -> withSocket browser \socket -> do
                    manager <- HTTP.newManager HTTP.defaultManagerSettings
                    running <- browserAt socket
                    IORef.writeIORef asked []
                    let again sites = do
                            (page, learned) <- fetch manager (Just running) sites (parsed ("http://127.0.0.1:" <> Text.pack (show port) <> path))
                            pure (textOf page, learned sites)
                    (first, once) <- again mempty
                    (second, twice) <- again once
                    (third, _) <- again twice
                    (,) [first, second, third] <$> IORef.readIORef asked
            thrice "/passed" >>= (@?= (map Right ["By the browser", "Let in", "Let in"], ["direct", "browser", "direct pass=1", "direct pass=1"]))
            thrice "/never" >>= (@?= (replicate 3 (Right "By the browser"), ["direct", "browser", "direct pass=1", "browser", "browser"]))
        , HUnit.testCase "a refusal's own page comes back when the browser has none, and a check of who asks is a failure in one line that names both ways" do
            fetching (Left "net::ERR_FAILED") "/refused" >>= \(page, _) -> textOf page @?= Right "Members only"
            fetching (Left "net::ERR_FAILED") "/challenged" >>= \(page, _) -> textOf page @?= Left "in the browser: net::ERR_FAILED; asked directly: a check that a person is asking"
            fetching (Right Rendered{url = "https://drawn.example/", status = 403, html = "<title>Just a moment...</title><p>Wait</p>", pass = passed}) "/challenged"
                >>= \(page, _) -> textOf page @?= Left "in the browser: a check that a person is asking; asked directly: a check that a person is asking"
            textOf <$> alone "/scripted" >>= (@?= Left "asked directly: a page with no text")
        , HUnit.testCase "a server that doesn't answer in time is a failure that says so, as is one that isn't there" do
            manager <- HTTP.newManager HTTP.defaultManagerSettings
            withSocket (\_ _ -> Concurrent.threadDelay 60_000_000 >> error "asked for a minute") \socket -> do
                silent <- socketManager socket
                running <- browserAt socket
                textOf . fst <$> fetchWithin Seconds{direct = 1, browser = 1} silent (Just running) mempty (parsed "http://silent.example/") >>= (@?= Left "in the browser: no answer within 1 s; asked directly: no answer within 1 s")
            port <- Warp.testWithApplication (pure \_ respond -> respond (html "" "")) pure
            (fst <$> fetch manager Nothing mempty (parsed ("http://127.0.0.1:" <> Text.pack (show port)))) >>= \case
                Left failure -> HUnit.assertBool (show failure) (failure.stage == Direct)
                Right page -> HUnit.assertFailure (show page)
        , HUnit.testCase "only http and https are URLs" do
            map (fmap urlText . parseURL) ["https://a.example/x", "http://a.example", "file:///etc/passwd", "a.example", "GET http://a.example"]
                @?= [Just "https://a.example/x", Just "http://a.example", Nothing, Nothing, Nothing]
        ]
