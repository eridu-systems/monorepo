-- | Searching, against a stand-in for SearXNG.
module EngineSpec (tests) where

import Data.IORef qualified as IORef
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Merkavah.Web.HTTP (socketManager)
import Merkavah.Web.Response (Failure (..), Stage (..))
import Merkavah.Web.Search (Engine (..), Hit (..), search)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Site
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

results :: Text
results = "{\"results\":[{\"title\":\" First \",\"url\":\"https://a.example/\",\"content\":\"The first.\",\"publishedDate\":\"2026-11-01T12:00:00\"},{\"title\":\"Second\",\"url\":\"https://b.example/\",\"content\":null,\"publishedDate\":null}]}"

-- | The tests of 'search'.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "searching"
        [ HUnit.testCase "SearXNG is asked for the query as JSON, and its results are hits" do
            asked <- IORef.newIORef ""
            withSocket (\request respond -> IORef.writeIORef asked (Wai.rawPathInfo request <> Wai.rawQueryString request) >> respond (replying HTTP.Types.status200 [] results)) \socket -> do
                manager <- socketManager socket
                search manager (SearXNG "http://localhost/") "a b"
                    >>= ( @?=
                            Right
                                [ Hit{url = parsed "https://a.example/", title = "First", snippet = "The first.", published = Just (fromGregorian 2026 11 1)}
                                , Hit{url = parsed "https://b.example/", title = "Second", snippet = "", published = Nothing}
                                ]
                        )
                IORef.readIORef asked >>= (@?= "/search?q=a%20b&format=json")
        , HUnit.testCase "no results is a failure that names the engines that refused, if any did" do
            manager <- HTTP.newManager HTTP.defaultManagerSettings
            let found body = withSite (const (replying HTTP.Types.status200 [] body)) \base -> search manager (SearXNG base) "a"
            found "{\"results\":[],\"unresponsive_engines\":[[\"duckduckgo\",\"CAPTCHA\"],[\"google cse\",\"too many requests\"]]}"
                >>= (@?= Left Failure{stage = Searching, reason = "no results, and no answer from duckduckgo (CAPTCHA), google cse (too many requests)"})
            found "{\"results\":[],\"unresponsive_engines\":[]}" >>= (@?= Right [])
            found "{\"results\":[{\"title\":\"A\",\"url\":\"https://a.example/\"}],\"unresponsive_engines\":[[\"duckduckgo\",\"CAPTCHA\"]]}"
                >>= (@?= Right [Hit{url = parsed "https://a.example/", title = "A", snippet = "", published = Nothing}])
        , HUnit.testCase "an answer that isn't results is a failure" do
            manager <- HTTP.newManager HTTP.defaultManagerSettings
            withSite (const (replying HTTP.Types.status429 [] "")) \base ->
                search manager (SearXNG base) "a" >>= (@?= Left Failure{stage = Searching, reason = "SearXNG answered 429"})
        ]
