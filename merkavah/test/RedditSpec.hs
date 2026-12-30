-- | Pages in the shape in which Reddit's site draws them, with made-up posts and people.
module RedditSpec (tests) where

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.IORef qualified as IORef
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Web.Fetch (browserAt, fetch)
import Merkavah.Web.Reddit
import Merkavah.Web.Rendered (Pass (..), Rendered (..))
import Merkavah.Web.Response (Page (..), describe)
import Merkavah.Web.URL (urlText)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Site (parsed, withSocket)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | Fetches the address with a browser that has the status and HTML for it, at an address with what the site's check adds, and gives what the browser was asked for too.
fetching :: Int -> Text -> Text -> IO (Either Text Page, [Text])
fetching status html address = do
    asked <- IORef.newIORef []
    let browser request respond = do
            urls <- foldMap pure . Aeson.decode <$> Wai.consumeRequestBodyStrict request
            IORef.modifyIORef asked (<> urls)
            respond (Wai.responseLBS HTTP.Types.status200 [] (Aeson.encode (Right Rendered{url = foldMap (Text.takeWhile (/= '?')) urls <> "?solution=1", status, html, pass = Pass{userAgent = "", cookies = []}} :: Either Text Rendered)))
    withSocket browser \socket -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        running <- browserAt socket
        (page, _) <- fetch manager (Just running) mempty (parsed address)
        (,) (either (Left . describe) Right page) <$> IORef.readIORef asked

recorded :: FilePath -> Text -> IO Page
recorded name address = do
    html <- Text.Encoding.decodeUtf8 <$> ByteString.readFile ("test/recorded/" <> name <> ".html")
    fetching 200 html address >>= either (HUnit.assertFailure . Text.unpack) pure . fst

has :: Text -> Text -> HUnit.Assertion
has text part = HUnit.assertBool (Text.unpack (part <> " isn't in " <> text)) (part `Text.isInfixOf` text)

-- | The tests of the pages of Reddit.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Reddit"
        [ HUnit.testCase "a page of any of Reddit's hosts is that of its main one, and a file isn't a page" do
            map
                (fmap urlText . addressOf . parsed)
                ["https://old.reddit.com/r/haskell/?sort=new#a", "http://reddit.com", "https://redd.it/1k3zb3c", "https://i.redd.it/a.png", "https://notreddit.com/r/haskell"]
                @?= [Just "https://www.reddit.com/r/haskell/?sort=new", Just "https://www.reddit.com/", Just "https://www.reddit.com/comments/1k3zb3c/", Nothing, Nothing]
        , HUnit.testCase "a post has its comments nested, each with its author and score, and says where those left folded are" do
            Page{title, url, text} <- recorded "reddit-post" "https://old.reddit.com/r/haskell/comments/1k3zb3c"
            (title, urlText url) @?= (Just "Instructions Courtyard Stair in Haskell Wool : r/haskell", "https://www.reddit.com/r/haskell/comments/1k3zb3c/")
            take 3 (Text.splitOn "\n\n" text)
                @?= ["# Instructions Courtyard Stair in Haskell Wool", "r/haskell · by temple · 2026-11-28 03:20 UTC · 90 points · 61 comments · announcement", "Hey all!"]
            mapM_
                (has text)
                [ "\n\n## 8 of 61 comments\n\n- **ThrEshold** · 9 points · [2026-11-28 14:52 UTC](https://www.reddit.com/r/haskell/comments/1k3zb3c/comment/51eqwnqnb43xb/)\n\n  "
                , "\n\n  - **temple** (OP) · 5 points · "
                , "\n\n      - 5 more replies: <https://www.reddit.com/r/haskell/comments/1k3zb3c/comment/42wqd038hcut5/>\n\n- **DrpfRq7092** · "
                , "\n\n  - 2 more replies: <https://www.reddit.com/r/haskell/comments/1k3zb3c/comment/22bm6ukzqb6z6/>\n\n- More comments, which come first in another order: <https://www.reddit.com/r/haskell/comments/1k3zb3c/?sort=new>"
                ]
        , HUnit.testCase "a list has what each kind of post shows, an account's comments, and the address of what comes next" do
            Page{text} <- recorded "reddit-list" "https://www.reddit.com/r/all/?after=t3_a&t=week"
            mapM_
                (has text)
                [ "**[WATER RETURNED barley Flood’s MARSH extraordinary shepherd by courtyard the Visitor Stair.](https://www.reddit.com/r/pics/comments/6phbq5a/water_returned_barley_market_marsh_extraordinary/)**\n\nr/pics · by extraordinary · 2026-12-24 20:40 UTC · 4282 points · 190 comments\n\n![Water Returned’s"
                , "](https://i.redd.it/e2kc8x2hwk5b9.jpeg)\n![Stair"
                , "\n\n> [My gathered fix for Haskell courtyard festivals](https://www.reddit.com/r/ProgrammingLanguages/comments/9secg3v/my_gathered_fix_for_haskell_courtyard_festivals/) [r/ProgrammingLanguages]"
                , "Poll, whose results only voters see:\n- Teleport together in the sheep any time\n- Evening"
                , "Comment on **["
                , "\n\n---\n\nMore, if there are any: <https://www.reddit.com/r/all/?t=week&after=t1_"
                ]
        , HUnit.testCase "a refusal says so, and Reddit isn't asked again without the browser" do
            fetching 403 "<p>You've been blocked by network security.</p>" "https://www.reddit.com/r/haskell/"
                >>= (@?= (Left "in the browser: Reddit refuses to show it (403)", ["https://www.reddit.com/r/haskell/"]))
        , HUnit.testCase "a post whose comments didn't come says so and isn't whole" do
            let post = "<shreddit-post comment-count=\"3\"></shreddit-post><shreddit-comment-tree></shreddit-comment-tree>"
            (page, _) <- fetching 200 post "https://www.reddit.com/r/haskell/comments/a/"
            either id (.text) page `has` "\n\n## 0 of 3 comments (Reddit didn't show them: deleted, or ask again)"
            map isWhole [post, "<p>Rules</p>", Text.replace "></shreddit-comment-tree" "><shreddit-comment ></shreddit-comment></shreddit-comment-tree" post] @?= [False, True, True]
        , HUnit.testCase "a page that is only a notice is a failure with it" do
            (page, _) <- fetching 200 "<main><rpl-dialog id='community-not-found-roadblock'><template><div slot='title'>We couldn't find that community</div></template></rpl-dialog></main>" "https://www.reddit.com/r/nothing/"
            page @?= Left "in the browser: Reddit says: We couldn't find that community"
        , HUnit.testCase "any other page is as it is" do
            (page, _) <- fetching 200 "<title>Rules</title><p>Be kind</p>" "https://www.reddit.com/r/haskell/about/rules"
            fmap (\found -> (found.text, urlText found.url)) page @?= Right ("Be kind", "https://www.reddit.com/r/haskell/about/rules/")
        ]
