-- | A real Chromium, of the dev shell, used through the socket as an agent does.
module BrowserSpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Computer (Act (..), Change (..), Place (..))
import Merkavah.Computer qualified as Computer
import Merkavah.Computer.Browser (withBrowser)
import Merkavah.Computer.Serve (serve)
import Merkavah.Computer.Words (changed)
import Merkavah.DevTools (Chromium (..))
import Network.HTTP.Types qualified as HTTP.Types
import Network.Socket qualified as Socket
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Directory qualified as Directory
import System.IO.Temp qualified as Temp
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | A window on a page with this body, in a browser of its own.
data Used = Used {act :: Act -> IO (Either Text Text), text :: IO (Either Text Text), view :: IO (Either Text ByteString.ByteString)}

on :: Text -> (Used -> IO a) -> IO a
on body action =
    Temp.withSystemTempDirectory "computer" \directory ->
        serving
            ( \request -> case Wai.rawPathInfo request of
                "/" -> body
                "/slow" -> "late"
                "/styled" -> "<a href='/'>Home</a><link rel=stylesheet href=/slow><p>the whole page</p>"
                _ -> "<p>Another page</p>"
            )
            \address -> with directory address action

-- | A site whose pages have these bodies, which gives a cookie for as long as the browser runs. Its page @/slow@ takes a second.
serving :: (Wai.Request -> Text) -> (Text -> IO a) -> IO a
serving body action = Warp.testWithApplication (pure site) \port -> action ("http://127.0.0.1:" <> Text.pack (show port) <> "/")
  where
    site request respond = do
        Monad.when (Wai.rawPathInfo request == "/slow") (Concurrent.threadDelay 1_000_000)
        respond (Wai.responseLBS HTTP.Types.status200 [(HTTP.Types.hContentType, "text/html; charset=utf-8"), ("Set-Cookie", "who=enki")] (ByteString.Lazy.fromStrict (Text.Encoding.encodeUtf8 (title request <> body request))))
    title request = if Wai.rawPathInfo request == "/slow" then "" else "<title>Page</title><body>"

with :: FilePath -> Text -> (Used -> IO a) -> IO a
with directory address action =
    Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \listener -> do
        let path = directory <> "/socket"
        Directory.removePathForcibly path
        Socket.bind listener (Socket.SockAddrUnix path)
        Socket.listen listener 5
        withBrowser Chromium{program = "chromium", arguments = ["--no-sandbox"]} (directory <> "/profile") \opening ->
            Async.withAsync (serve 60 listener opening) \_ -> do
                name <- Computer.ask path Computer.open address >>= either (HUnit.assertFailure . Text.unpack) pure
                _ <- Computer.ask path Computer.text name
                used <-
                    action
                        Used
                            { act = \what -> fmap (\change -> changed change.before change.after) <$> Computer.ask path Computer.act (name, what)
                            , text = Computer.ask path Computer.text name
                            , view = Computer.ask path Computer.look name
                            }
                used <$ Computer.ask path Computer.close name

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Browser"
        [ HUnit.testCase "a form is filled in by words, and what changed is told" do
            on ("<form onsubmit=\"event.preventDefault(); r.textContent = [t.value, c.value, d.value, k.checked].join()\"><label>Title <input id=t value=old></label><select id=c aria-label=City><option>Ur<option>Kish</select><input id=d type=date aria-label=Day><label><input id=k type=checkbox>Sealed</label><button><i>\xf090</i>Send</button></form><p id=r></p><p>" <> Text.replicate 40 "The rations of the month. " <> "</p>") \window -> do
                window.act (Fill "Title" "barley, 2 < 3") >>= (@?= Right "- Title [field Title: old] [choice City: Ur, of Ur / Kish] [field Day: ] [checkbox Sealed, off] [button Send]\n+ Title [field Title: barley, 2 < 3, focused] [choice City: Ur, of Ur / Kish] [field Day: ] [checkbox Sealed, off] [button Send]\n")
                window.act (Fill "City" "Uruk") >>= (@?= Left "it has no choice \"Uruk\", but Ur, Kish")
                _ <- window.act (Fill "City" "Kish")
                window.act (Fill "Day" "25.12.2026") >>= (@?= Left "it takes a date as 2026-12-25")
                _ <- window.act (Fill "Day" "2026-12-25")
                _ <- window.act (Click "Sealed")
                sent <- window.act (Click "Send")
                HUnit.assertBool (show sent) (either (const False) ("+ barley, 2 < 3,Kish,2026-12-25,true\n" `Text.isInfixOf`) sent)
        , HUnit.testCase "a pixel is the picture's own, a field there is written in, and keys go to it" do
            on "<style>body{margin:0}</style><input id=i style='position:absolute;left:600px;top:360px;width:80px;height:40px' value=x onkeydown=\"if (event.key == 'Enter') r.textContent = i.value\"><p id=r></p>" \window -> do
                Right picture <- window.view
                ByteString.take 4 picture @?= "RIFF"
                _ <- window.act (Fill (At 640 380) "emmer")
                pressed <- window.act (Press "!<Return>")
                HUnit.assertBool (show pressed) (either (const False) ("+ emmer!\n" `Text.isInfixOf`) pressed)
        , HUnit.testCase "what a click asks for is waited for" do
            on "<button onclick=\"fetch('/slow').then(answer => answer.text()).then(text => r.textContent = text)\">Load</button><p id=r></p>" \window ->
                window.act (Click "Load") >>= (@?= Right "- [button Load]\n+ [button Load, focused]\n+ late\n")
        , HUnit.testCase "a box of the page's is read and answered" do
            on "<button onclick=\"r.textContent = 'You said ' + prompt('Who?')\">Ask</button><p id=r></p>" \window -> do
                window.act (Click "Ask") >>= (@?= Right "The page asks:\nWho?\n[field Answer: ]\n[button OK]\n[button Cancel]\n")
                window.view >>= (@?= Left "the page asks something first: click \"OK\" or \"Cancel\"")
                answered <- window.act (Fill "Answer" "Enki")
                HUnit.assertBool (show answered) (either (const False) ("You said Enki" `Text.isInfixOf`) answered)
        , HUnit.testCase "a tab that a link opens is what is seen, until it is left" do
            on "<a href=/other target=_blank>Other</a>" \window -> do
                opened <- window.act (Click "Other")
                HUnit.assertBool (show opened) (either (const False) ("Another page" `Text.isInfixOf`) opened)
                back <- window.act (Press "<Alt-Left>")
                HUnit.assertBool (show back) (either (const False) ("[Other" `Text.isInfixOf`) back)
        , HUnit.testCase "frames are read and clicked in" do
            on "<div style='height:2000px'></div><iframe srcdoc=\"<p style='height:300px'></p><button onclick='this.textContent = &quot;Done&quot;'>Inner</button>\"></iframe>" \window -> do
                window.act (Click "Inner") >>= (@?= Right "- [button Inner]\n+ [button Done, focused]\n")
        , HUnit.testCase "what a pointer can't reach is clicked all the same" do
            on "<button onclick=\"r.textContent = 'clicked'\">Under</button><p id=r></p><div style='position:fixed;inset:0;background:white'></div>" \window -> do
                clicked <- window.act (Click "Under")
                HUnit.assertBool (show clicked) (either (const False) ("+ clicked\n" `Text.isInfixOf`) clicked)
        , HUnit.testCase "what comes by itself is waited for" do
            on "<p id=r>Loading</p><script>setTimeout(() => r.textContent = 'barley', 4000)</script>" \window ->
                window.act Wait >>= (@?= Right "- Loading\n+ barley\n")
        , HUnit.testCase "a page that waits for its style is waited for" do
            on "<a href=/styled>Next</a>" \window -> do
                after <- window.act (Click "Next")
                HUnit.assertBool (show after) (either (const False) ("the whole page" `Text.isInfixOf`) after)
        , HUnit.testCase "a page without words says how to see it" do
            on "<div style='width:9px;height:9px;background:red'></div>" \window -> do
                text <- window.text
                HUnit.assertBool (show text) (either (const False) ("(nothing here has words: `look` shows it)" `Text.isInfixOf`) text)
        , HUnit.testCase "a login that lasts as long as a browser runs is there when it runs again" do
            Temp.withSystemTempDirectory "computer" \directory ->
                serving (maybe "nobody" Text.Encoding.decodeUtf8Lenient . lookup "Cookie" . Wai.requestHeaders) \address -> do
                    first <- with directory address (.text)
                    first @?= Right ("Page <" <> address <> ">\nnobody\n")
                    again <- with directory address (.text)
                    again @?= Right ("Page <" <> address <> ">\nwho=enki\n")
        ]
