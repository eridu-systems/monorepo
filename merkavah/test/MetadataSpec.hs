-- | Tests of the model metadata.
module MetadataSpec (tests) where

import Control.Concurrent.STM qualified as STM
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Set qualified as Set
import Data.Text qualified as Text
import Merkavah.Inference.Metadata (Metadata (..))
import Merkavah.Inference.Metadata qualified as Metadata
import Merkavah.Inference.Metadata.Lookup qualified as Lookup
import Merkavah.Inference.Request qualified as Request
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

data Asked = Asked {path :: ByteString.ByteString, keys :: [ByteString.ByteString]}

withServer :: [(ByteString.ByteString, LazyByteString.ByteString)] -> (Text.Text -> IO [Asked] -> IO a) -> IO a
withServer bodies action = do
    asked <- STM.newTVarIO []
    let served request respond = do
            STM.atomically (STM.modifyTVar' asked (Asked (Wai.rawPathInfo request) [value | (name, value) <- Wai.requestHeaders request, name `elem` ["x-api-key", "authorization"]] :))
            respond case lookup (Wai.rawPathInfo request) bodies of
                Just body -> Wai.responseLBS HTTP.Types.status200 [] body
                Nothing -> Wai.responseLBS HTTP.Types.status404 [] "not found"
    Warp.testWithApplication (pure served) \port -> action ("http://127.0.0.1:" <> Text.pack (show port)) (reverse <$> STM.readTVarIO asked)

openRouterList :: IO LazyByteString.ByteString
openRouterList = LazyByteString.readFile ("test" </> "fixtures" </> "openrouter-models.json")

withLookup :: [(ByteString.ByteString, LazyByteString.ByteString)] -> (Lookup.Lookup -> Text.Text -> IO [Asked] -> IO a) -> IO a
withLookup bodies action = do
    list <- openRouterList
    withServer (("/openrouter/models", list) : bodies) \base asked -> do
        source <- Lookup.newLookup (base <> "/openrouter")
        action source base asked

keyFile :: FilePath -> IO FilePath
keyFile directory = do
    ByteString.writeFile (directory </> "key") "sk-the-key\n"
    pure (directory </> "key")

priced :: Metadata -> Maybe (Rational, Rational, Rational)
priced metadata = (\p -> (toRational p.timeToLive, p.writeMultiplier, p.readMultiplier)) <$> metadata.cachePricing

-- | The tests of the model metadata.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "model metadata"
        [ HUnit.testCase "OpenRouter's list gives a Claude model's window, output, efforts and the hour-long cache's price, by our name for it with dashes, with or without the vendor, and not a variant's" do
            withLookup [] \source base _ -> do
                let subscription = Request.Endpoint{url = base <> "/v1", key = Request.NoKey, kind = Request.ChatCompletions}
                opus <- Lookup.metadataOf source subscription "claude-opus-5-5"
                opus.window @?= Just 1000000
                opus.maxOutput @?= Just 128000
                opus.efforts @?= Just (Set.fromList [Request.Low, Request.Medium, Request.High, Request.XHigh, Request.Max])
                priced opus @?= Just (3600, 2, 1 / 20)
                Lookup.metadataOf source subscription "anthropic/claude-opus-5.5" >>= (@?= opus)
                (priced <$> Lookup.metadataOf source subscription "claude-haiku-5-5") >>= (@?= Just (3600, 2, 1 / 10))
                (priced <$> Lookup.metadataOf source subscription "claude-fable-5-2") >>= (@?= Just (3600, 2, 1 / 40))
                (priced <$> Lookup.metadataOf source subscription "claude-opus-5") >>= (@?= Just (3600, 2, 1 / 10))
        , HUnit.testCase "a model with no hour-long write price has no cache pricing, and a model the list lacks, or has under two vendors, is unknown" do
            withLookup [] \source base _ -> do
                let subscription = Request.Endpoint{url = base <> "/v1", key = Request.NoKey, kind = Request.ChatCompletions}
                deepseek <- Lookup.metadataOf source subscription "deepseek/deepseek-v4.1-flash"
                deepseek.window @?= Just 1048576
                deepseek.cachePricing @?= Nothing
                Lookup.metadataOf source subscription "gemini-3.8-flash" >>= \flash -> (flash.window, flash.efforts) @?= (Just 1048576, Just (Set.fromList [Request.Low, Request.Medium, Request.High]))
                Lookup.metadataOf source subscription "gemini-4-neon" >>= \neon -> neon.efforts @?= Just (Set.fromList [Request.Low, Request.Medium, Request.High, Request.XHigh])
                Lookup.metadataOf source subscription "no-such-model" >>= (@?= mempty)
        , HUnit.testCase "the list is asked once for any number of models, with no key" do
            withLookup [] \source base asked -> do
                let subscription = Request.Endpoint{url = base <> "/v1", key = Request.NoKey, kind = Request.ChatCompletions}
                mapM_ (Lookup.metadataOf source subscription) ["claude-opus-5-5", "claude-haiku-5-5", "claude-opus-5-5", "nonesuch"]
                asked >>= \requests -> [(request.path, request.keys) | request <- requests, request.path == "/openrouter/models"] @?= [("/openrouter/models", [])]
        , HUnit.testCase "Anthropic's model endpoint gives the window, the reply and the efforts it supports, sent with the API's key, before OpenRouter's list" do
            Temp.withSystemTempDirectory "metadata-spec" \directory -> do
                credential <- keyFile directory
                let body = "{\"id\":\"claude-opus-5-5\",\"type\":\"model\",\"max_input_tokens\":900000,\"max_tokens\":64000,\"capabilities\":{\"effort\":{\"supported\":true,\"low\":{\"supported\":true},\"high\":{\"supported\":true},\"xhigh\":{\"supported\":false},\"max\":{\"supported\":false}}}}"
                withLookup [("/v1/models/claude-opus-5-5", body)] \source base asked -> do
                    metadata <- Lookup.metadataOf source Request.Endpoint{url = base <> "/v1", key = Request.KeyFile credential, kind = Request.Messages} "claude-opus-5-5"
                    metadata.window @?= Just 900000
                    metadata.maxOutput @?= Just 64000
                    metadata.efforts @?= Just (Set.fromList [Request.Low, Request.High])
                    priced metadata @?= Just (3600, 2, 1 / 20)
                    asked >>= \requests -> [request.keys | request <- requests, request.path == "/v1/models/claude-opus-5-5"] @?= [["sk-the-key", "Bearer sk-the-key"]]
        , HUnit.testCase "llama-server's /props gives the window it serves and the efforts its template takes, over OpenRouter's, which fills in the rest" do
            Temp.withSystemTempDirectory "metadata-spec" \directory -> do
                credential <- keyFile directory
                let props = "{\"default_generation_settings\":{\"n_ctx\":32768,\"params\":{}},\"chat_template_caps\":{\"reasoning_effort_levels\":[\"low\",\"medium\",\"high\"]},\"build_info\":\"b1\"}"
                withLookup [("/props", props)] \source base _ -> do
                    metadata <- Lookup.metadataOf source Request.Endpoint{url = base <> "/v1", key = Request.KeyFile credential, kind = Request.ChatCompletions} "deepseek-v4.1-flash"
                    metadata.window @?= Just 32768
                    metadata.efforts @?= Just (Set.fromList [Request.Low, Request.Medium, Request.High])
                    metadata.maxOutput @?= Just 393216
        , HUnit.testCase "a server that doesn't say, and a model that the list lacks, leave everything unknown, and an answer that is not the server's is not believed" do
            Temp.withSystemTempDirectory "metadata-spec" \directory -> do
                credential <- keyFile directory
                withLookup [("/props", "<html>not json</html>"), ("/v1/models", "{\"data\":[{\"id\":\"local-model\",\"object\":\"model\"}]}")] \source base _ -> do
                    Lookup.metadataOf source Request.Endpoint{url = base <> "/v1", key = Request.KeyFile credential, kind = Request.ChatCompletions} "local-model" >>= (@?= mempty)
        , HUnit.testCase "vLLM's model list gives the window of the model asked for" do
            Temp.withSystemTempDirectory "metadata-spec" \directory -> do
                credential <- keyFile directory
                withLookup [("/v1/models", "{\"data\":[{\"id\":\"other\",\"max_model_len\":1},{\"id\":\"local-model\",\"max_model_len\":131072}]}")] \source base _ -> do
                    Lookup.metadataOf source Request.Endpoint{url = base <> "/v1", key = Request.KeyFile credential, kind = Request.ChatCompletions} "local-model" >>= \metadata -> metadata.window @?= Just 131072
        , HUnit.testCase "a refusal of a prompt as too long states the window in the words of the API that refused it" do
            let stated = Metadata.windowStatedBy
            stated "prompt is too long: 215000 tokens > 200000 maximum" @?= Just 200000
            stated "This model's maximum context length is 131072 tokens. However, your messages resulted in 140000 tokens." @?= Just 131072
            stated "the request exceeds the available context size (n_ctx = 8192 tokens), try increasing it" @?= Just 8192
            stated "The input token count (1100000) exceeds the maximum number of tokens allowed (1048576)." @?= Just 1048576
            stated "prompt is too long" @?= Nothing
        ]
