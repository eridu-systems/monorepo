-- | Pages drawn by the real Chromium, of the dev shell, from a stand-in web.
module ChromiumSpec (tests) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Web.Chromium
import Merkavah.Web.Reddit qualified as Reddit
import Merkavah.Web.Rendered (Cookie (..), Pass (..))
import Site
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | Without its own sandbox, which a Nix build's leaves no room for.
chromium :: Chromium
chromium = Chromium{program = "chromium", arguments = ["--no-sandbox"]}

script :: Text -> Text
script code = "<script>" <> code <> "</script>"

-- | The tests of 'render'.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Chromium"
        [ HUnit.testCase "a page is what its scripts have made of it, where they have led" do
            let site = \case
                    "/check" -> html "Just a moment..." ("Wait" <> script "document.cookie = 'pass=1'; setTimeout(() => location = '/page', 1500)")
                    _ -> html "Page" ("<p id=p></p>" <> script "setTimeout(() => p.textContent = 'By ' + /Headless/.test(navigator.userAgent), 700)")
            withSite site \base -> do
                drawn <- render chromium Nothing (parsed (base <> "/check")) >>= either (HUnit.assertFailure . Text.unpack) pure
                (drawn.url, drawn.status, [(cookie.name, cookie.value) | cookie <- drawn.pass.cookies]) @?= (base <> "/page", 200, [("pass", "1")])
                HUnit.assertBool (show drawn) ("<p id=\"p\">By false</p>" `Text.isInfixOf` drawn.html)
        , HUnit.testCase "a post's folds are opened, those in others too, the largest first, and a list is scrolled until it is long" do
            let fold number inside = "<faceplate-partial src='/svc/shreddit/more-comments/a'><button onclick='opened(this)' data-inside=\"" <> inside <> "\"><faceplate-number number=" <> number <> "></faceplate-number></button></faceplate-partial>"
                open = script "function opened(button) { p.textContent += button.firstChild.getAttribute('number') + ' '; button.parentElement.outerHTML = button.dataset.inside }"
                site = \case
                    "/post" -> html "Post" ("<p id=p>Opened </p><shreddit-comment-tree>" <> fold "2" "" <> fold "9" (Text.replace "\"" "&quot;" (fold "3" "")) <> "</shreddit-comment-tree>" <> open)
                    _ -> html "List" ("<p id=p>List</p>" <> script "addEventListener('scroll', () => { for (let i = 0; i < 15; i++) document.body.append(document.createElement('shreddit-post')); p.style.height = parseInt(p.style.height) + 900 + 'px' }); p.style.height = '3000px'")
                drawing base path = render chromium (Just Reddit.unfolding) (parsed (base <> path)) >>= either (HUnit.assertFailure . Text.unpack) (pure . (.html))
            withSite site \base -> do
                post <- drawing base "/post"
                HUnit.assertBool (show post) ("Opened 9 3 2 </p>" `Text.isInfixOf` post)
                list <- drawing base "/list"
                HUnit.assertBool (show list) (Text.count "<shreddit-post>" list `elem` [30, 45])
        , HUnit.testCase "a page too busy to answer for a while is looked at again" do
            let busy = script "setTimeout(() => { const end = Date.now() + 4500; while (Date.now() < end); p.textContent = 'Done' }, 350)"
            withSite (const (html "Busy" ("<p id=p>Wait</p>" <> busy))) \base ->
                render chromium Nothing (parsed (base <> "/")) >>= either (HUnit.assertFailure . Text.unpack) (\drawn -> HUnit.assertBool (show drawn) ("Done" `Text.isInfixOf` drawn.html))
        , HUnit.testCase "a picture of a page is a PNG, also of one without text" do
            withSite (const (html "Goat" "<svg width=90 height=90><circle r=40 cx=45 cy=45 /></svg>")) \base ->
                picture chromium (parsed (base <> "/")) >>= either (HUnit.assertFailure . Text.unpack) (\png -> ByteString.take 4 png @?= "\x89PNG")
        , HUnit.testCase "a page that can't be reached is the reason, as is a Chromium that doesn't run" do
            render chromium Nothing (parsed "http://127.0.0.1:1/") >>= (@?= Left "net::ERR_UNSAFE_PORT")
            render chromium{program = "false"} Nothing (parsed "http://127.0.0.1:1/") >>= either (const (pure ())) (HUnit.assertFailure . show)
        ]
