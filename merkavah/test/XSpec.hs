-- | X's posts, from answers in the shape of FxTwitter's, with made-up posts and people.
module XSpec (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Web.Fetch (fetch)
import Merkavah.Web.Response (Failure (..), Page (..))
import Merkavah.Web.URL (urlText)
import Merkavah.Web.X (Source (..), pageIn, sourceOf)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Site
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

recorded :: FilePath -> IO ByteString
recorded name = ByteString.readFile ("test/recorded/" <> name <> ".json")

textIn :: Source -> ByteString -> Either Text Text
textIn source = fmap (.text) . (\body -> pageIn (parsed "https://x.com/") source body [])

-- | Fetches the post from a web where both sites are a server that answers FxTwitter's address with the recording, and any other with a page.
fetching :: FilePath -> IO (Either Failure Page)
fetching name = do
    answer <- Text.Encoding.decodeUtf8 <$> recorded name
    let web request respond = respond case (Wai.rawPathInfo request, Wai.rawQueryString request) of
            ("/2/conversation/7733439578074794584", "") -> replying HTTP.Types.status200 [] answer
            ("/2/conversation/7733439578074794584", "?cursor=next%20page") -> replying HTTP.Types.status200 [] "{\"replies\":[{\"type\":\"tombstone\",\"message\":\"Deleted\"}],\"cursor\":{\"bottom\":\"last\"}}"
            ("/2/conversation/7733439578074794584", _) -> replying HTTP.Types.status200 [] "{\"replies\":[]}"
            _ -> html "X" "<p>From X</p>"
    Warp.testWithApplication (pure web) \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerModifyRequest = \request -> pure request{HTTP.host = "127.0.0.1", HTTP.port = port, HTTP.secure = False}}
        fst <$> fetch manager Nothing mempty (parsed "https://x.com/particular/status/7733439578074794584")

-- | The tests of the posts of X.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "X"
        [ HUnit.testCase "a post's and an account's address are read, and any other is left to the site" do
            map
                (sourceOf . parsed)
                ["https://x.com/clay/status/20?s=46", "https://mobile.twitter.com/clay/status/20/photo/1", "https://x.com/i/web/status/20", "https://X.com/clay/", "https://x.com/search?q=a", "https://x.com/clay/status/new", "https://x.com/", "https://x.com/clay/followers", "https://notx.com/clay/status/20"]
                @?= [Just (Conversation "20"), Just (Conversation "20"), Just (Conversation "20"), Just (Timeline "clay"), Just (Timeline "search"), Nothing, Nothing, Nothing, Nothing]
        , HUnit.testCase "a post comes after what it answers and before its replies" do
            page <- fetching "reply" >>= either (HUnit.assertFailure . show) pure
            (page.title, page.status, urlText page.url) @?= (Just "Ned Caravan (@particular) on X", 200, "https://x.com/particular/status/7733439578074794584")
            let (before, replies) = Text.breakOn "## Replies" page.text
            take 3 (Text.splitOn "\n\n" before) @?= ["**clay (@clay)** · [2006-03-21 20:50 UTC](https://x.com/clay/status/20) · 19258 replies, 125160 reposts, 327010 likes", "just written up my water", "---"]
            HUnit.assertBool (show before) ("@clay River from the shadow" `Text.isInfixOf` before && not ("answers" `Text.isInfixOf` before))
            HUnit.assertBool (show replies) ("## Replies, 3 of " `Text.isPrefixOf` replies && "Twitter is now your X" `Text.isInfixOf` replies && "\n\n---\n\nDeleted" `Text.isSuffixOf` replies && not ("answers" `Text.isInfixOf` replies))
        , HUnit.testCase "an article is Markdown with its images, and a reply to a reply says whom it answers" do
            text <- either (HUnit.assertFailure . Text.unpack) pure . textIn (Conversation "6639060626171309834") =<< recorded "article"
            mapM_
                (\part -> HUnit.assertBool (Text.unpack (part <> " isn't in " <> text)) (part `Text.isInfixOf` text))
                ["# How to Agriculture in Gate", "\n\n## Jars 1: Seal your Window sometimes\n\n![](https://pbs.twimg.com/media/HZ1a-asTRONoMeR.jpg)\n\n", "answers [@tam_bel_](https://x.com/tam_bel_/status/8544258129076365794)"]
        , HUnit.testCase "an account's posts say who reposted them, and have their images" do
            text <- either (HUnit.assertFailure . Text.unpack) pure . textIn (Timeline "clay") =<< recorded "timeline"
            Text.count "reposted by @clay" text @?= 4
            HUnit.assertBool (show text) ("![](https://pbs.twimg.com/media/KyY0QsWMcHLtw-M.png?name=orig)" `Text.isInfixOf` text)
        , HUnit.testCase "a poll, a note, a link, a quoted post and one that X doesn't show are in the text" do
            textIn (Conversation "2") "{\"thread\":[{\"type\":\"tombstone\",\"message\":\"Deleted\"},{\"type\":\"status\",\"id\":\"2\",\"url\":\"u\",\"text\":\"Which?\",\"created_timestamp\":0,\"author\":{\"name\":\"A\",\"screen_name\":\"a\"},\"replies\":0,\"reposts\":0,\"likes\":0,\"poll\":{\"choices\":[{\"label\":\"Tea\",\"count\":3},{\"label\":\"Rum\",\"count\":1}]},\"community_note\":{\"text\":\"Mind.\"},\"card\":{\"url\":\"https://c.example\",\"title\":\"A [card]\"},\"quote\":{\"type\":\"status\",\"id\":\"1\",\"url\":\"v\",\"text\":\"One\\n\\nTwo\",\"created_timestamp\":0,\"author\":{\"name\":\"B\",\"screen_name\":\"b\"},\"replies\":0,\"reposts\":0,\"likes\":0}}]}"
                @?= Right "Deleted\n\n---\n\n**A (@a)** · [1970-01-01 00:00 UTC](u) · 0 replies, 0 reposts, 0 likes\n\nWhich?\n\n- Tea: 3 votes\n- Rum: 1 votes\n\n[A card](https://c.example)\n\nCommunity note: Mind.\n\n> **B (@b)** · [1970-01-01 00:00 UTC](v) · 0 replies, 0 reposts, 0 likes\n>\n> One\n>\n> Two"
        , HUnit.testCase "what FxTwitter doesn't have is fetched from X" do
            fmap (.text) <$> fetching "missing" >>= (@?= Right "From X")
        ]
