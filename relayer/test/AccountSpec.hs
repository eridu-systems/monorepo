-- | Several accounts behind one endpoint. They are subscriptions run by the stand-ins of the CLIs ("FakeClaude", "FakeAgy") and keys that go to a stand-in for the model API ("FakeAPI"), routed by model, cache and room, with the pool's numbers in the headers.
module AccountSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import FakeAPI qualified
import Fixture
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as Types
import Relayer.Account qualified as Account
import Relayer.Configuration (Configuration (..))
import Relayer.Dialect (Dialect (..))
import Relayer.Facts qualified as Facts
import ScriptSupport (writeScript)
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.IO.Temp qualified as Temp
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "accounts"
        [ HUnit.testCase "a request goes to the account that serves its model, and the response has the pool's room and the model's context window" routing
        , HUnit.testCase "the request reaches a key's API as it came, and the answer comes back as it was, without the account's own rate limits" transparency
        , HUnit.testCase "what the client is told of an API that can't be reached doesn't have the account's key" unreachable
        , HUnit.testCase "a key's spending is counted, from a message and from a stream, kept in the state directory, and takes the room down" spending
        , HUnit.testCase "requests that end at once are all in the usage file" endingTogether
        , HUnit.testCase "an account that refuses before answering passes the request on, and the last refusal is the client's" failover
        , HUnit.testCase "a conversation stays on the account whose cache holds it, though another has more room" affinity
        , HUnit.testCase "a conversation stays on the account whose cache holds it when relayer has been restarted" affinityOverRestart
        , HUnit.testCase "a request goes to the account with the most room, and the pool is the room of all of them" room
        , HUnit.testCase "an account whose context window can't hold the request is not tried and not in the pool, and a request that fits none is refused" contextWindow
        , HUnit.testCase "a subscription's share of a window per million tokens is measured from what its requests move, and gives the pool's room and refill" measurement
        , HUnit.testCase "a Claude model served by agy goes to it under agy's own name for it" agy
        , HUnit.testCase "a model that no account serves is refused" unserved
        , HUnit.testCase "an account whose token file is missing or empty is passed over until the token is there, and a request that only such accounts serve is refused" login
        ]

prices :: Facts.Prices
prices = Facts.Prices{input = 3, output = 15, cacheWrite = 3.75, cacheRead = 0.3}

facts :: Facts.Facts
facts = Facts.none{Facts.prices = Just prices, Facts.contextWindow = Just 200000}

keyAccount :: FilePath -> FakeAPI.FakeAPI -> Text -> Double -> [(Text, Facts.Facts)] -> IO Account.Description
keyAccount directory api name credit models = do
    let keyFile = directory </> Text.unpack name <> ".key"
    writeFile keyFile (Text.unpack name <> "-secret\n")
    pure Account.Description{name, models = Account.Listed (Map.fromList models), source = Account.APISource{speaks = [Messages], baseUrl = api.baseURL, keyFile = Just keyFile, creditUsd = Just credit}}

subscriptionAccount :: FilePath -> Text -> Double -> [(Text, Facts.Facts)] -> IO Account.Description
subscriptionAccount directory name step models = do
    executable <- Environment.getExecutablePath
    script <- writeScript (directory </> Text.unpack name <> "-claude") ("export FAKE_CLAUDE_STEP=" <> show step <> "\nexec " <> show executable <> " --fake-claude " <> show (directory </> "log") <> " \"$@\"\n")
    pure Account.Description{name, models = Account.Listed (Map.fromList models), source = Account.ClaudeCodeSource{stateDirectory = Nothing, command = Just script, oauthTokenFile = Nothing}}

model :: Text
model = "claude-opus-test"

asking :: Text -> [Aeson.Value] -> Aeson.Value
asking name = withModel name . conversation

streaming :: Aeson.Value -> Aeson.Value
streaming = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "stream" (Aeson.Bool True) object)
    other -> other

send :: Fixture -> Aeson.Value -> IO (Int, [Types.Header], ByteString.Lazy.Char8.ByteString)
send fixture = postWithHeaders fixture [("x-api-key", "test-key")]

header :: Types.HeaderName -> [Types.Header] -> Maybe String
header name headers = ByteString.Char8.unpack <$> lookup name headers

number :: Types.HeaderName -> [Types.Header] -> Double
number name headers = maybe (error ("no header " <> show name)) read (header name headers)

near :: Double -> Double -> HUnit.Assertion
near expected actual = HUnit.assertBool (show actual <> " is not near " <> show expected) (abs (actual - expected) <= 1e-6 * max 1 (abs expected))

received :: FakeAPI.FakeAPI -> IO Int
received api = length <$> api.received

routing :: IO ()
routing = FakeAPI.withFakeAPI [] \first -> FakeAPI.withFakeAPI [] \second ->
    withAccounts id (\directory _ -> sequence [keyAccount directory first "alpha" 10 [("claude-alpha", facts)], keyAccount directory second "beta" 20 [("claude-beta", facts{Facts.contextWindow = Just 1000000})]]) \fixture -> do
        (status, headers, _) <- send fixture (streaming (asking "claude-beta" [user "hi"]))
        status @?= 200
        near (20 / 3e-6) (number "x-relayer-room-tokens" headers)
        header "x-relayer-refill-tokens-per-hour" headers @?= Just "0"
        header "x-relayer-context-window" headers @?= Just "1000000"
        received first >>= (@?= 0)
        received second >>= (@?= 1)

transparency :: IO ()
transparency = FakeAPI.withFakeAPI [(FakeAPI.message "end_turn" [FakeAPI.textBlock "hello"]){FakeAPI.headers = [("anthropic-ratelimit-requests-remaining", "7"), ("request-id", "req-1")]}] \api ->
    withAccounts id (\directory _ -> sequence [keyAccount directory api "alpha" 10 [("claude-alpha", facts)]]) \fixture -> do
        let body = asking "claude-alpha" [user "hi"]
        (status, headers, answer) <- send fixture body
        status @?= 200
        api.receivedBodies >>= (@?= [ByteString.Lazy.Char8.toStrict (Aeson.encode body)])
        HUnit.assertBool (show answer) ("event: message_start" `ByteString.Char8.isPrefixOf` ByteString.Lazy.Char8.toStrict answer)
        header "request-id" headers @?= Just "req-1"
        header "anthropic-ratelimit-requests-remaining" headers @?= Nothing

unreachable :: IO ()
unreachable = FakeAPI.withFakeAPI [] \api ->
    -- nothing listens on port 1
    withAccounts id (\directory _ -> sequence [keyAccount directory api{FakeAPI.baseURL = "http://127.0.0.1:1"} "alpha" 10 [("claude-alpha", facts)]]) \fixture -> do
        (status, _, answer) <- send fixture (asking "claude-alpha" [user "hi"])
        status @?= 502
        HUnit.assertBool (show answer) (not ("alpha-secret" `ByteString.Char8.isInfixOf` ByteString.Lazy.Char8.toStrict answer))

spending :: IO ()
spending = FakeAPI.withFakeAPI [] \api ->
    withAccounts id (\directory _ -> sequence [keyAccount directory api "alpha" 10 [("claude-alpha", facts)]]) \fixture -> do
        (_, before, body) <- send fixture (streaming (asking "claude-alpha" [user "hi"]))
        HUnit.assertBool (show body) ("event: message_stop" `ByteString.Char8.isInfixOf` ByteString.Lazy.Char8.toStrict body)
        near (10 / 3e-6) (number "x-relayer-room-tokens" before)
        (_, headers, _) <- send fixture (asking "claude-alpha" [user "hi"])
        near ((10 - 9e-5) / (4.5e-5 / 7)) (number "x-relayer-room-tokens" headers)
        (_, later, _) <- send fixture (asking "claude-alpha" [user "hi"])
        near ((10 - 1.35e-4) / (4.5e-5 / 7)) (number "x-relayer-room-tokens" later)
        saved <- readFile (fixture.configuration.stateDirectory </> "usage" </> "alpha.json")
        HUnit.assertBool saved ("\"spent\"" `Text.isInfixOf` Text.pack saved)

endingTogether :: IO ()
endingTogether = FakeAPI.withFakeAPI [] \api ->
    withAccounts id (\_ _ -> pure []) \fixture -> do
        account <- Account.open fixture.configuration =<< keyAccount fixture.configuration.stateDirectory api "alpha" 10 [("claude-alpha", facts)]
        begun <- traverse (const (Account.begin account)) [1 .. 200 :: Int]
        Async.forConcurrently_ begun \request -> Account.finish account request "claude-alpha" facts (Just Facts.Usage{input = 1e6, cacheWrite = 0, cacheRead = 0, output = 0, dollars = Nothing})
        saved <- Aeson.eitherDecodeFileStrict (fixture.configuration.stateDirectory </> "usage" </> "alpha.json")
        fmap (Aeson.KeyMap.lookup "spent") saved @?= Right (Just (Aeson.Number 600))

failover :: IO ()
failover = do
    FakeAPI.withFakeAPI [FakeAPI.refusal 429 "rate_limit_error" "slow down"] \first -> FakeAPI.withFakeAPI [] \second ->
        withAccounts id (\directory _ -> sequence [keyAccount directory first "alpha" 10 [(model, facts)], keyAccount directory second "beta" 10 [(model, facts)]]) \fixture -> do
            (status, _, _) <- send fixture (asking model [user "hi"])
            status @?= 200
            received first >>= (@?= 1)
            received second >>= (@?= 1)
    FakeAPI.withFakeAPI [FakeAPI.refusal 429 "rate_limit_error" "first"] \first -> FakeAPI.withFakeAPI [FakeAPI.refusal 429 "rate_limit_error" "last"] \second ->
        withAccounts id (\directory _ -> sequence [keyAccount directory first "alpha" 10 [(model, facts)], keyAccount directory second "beta" 10 [(model, facts)]]) \fixture -> do
            (status, _, refused) <- send fixture (asking model [user "hi"])
            status @?= 429
            HUnit.assertBool (show refused) ("last" `ByteString.Char8.isInfixOf` ByteString.Lazy.Char8.toStrict refused)

affinity :: IO ()
affinity = FakeAPI.withFakeAPI [] \small -> FakeAPI.withFakeAPI [FakeAPI.refusal 429 "rate_limit_error" "slow down"] \large ->
    withAccounts id (\directory _ -> sequence [keyAccount directory small "small" 1 [(model, facts)], keyAccount directory large "large" 1000 [(model, facts)]]) \fixture -> do
        (status, _, _) <- send fixture (asking model [user "one"])
        status @?= 200
        received large >>= (@?= 1)
        received small >>= (@?= 1)
        (status', _, _) <- send fixture (asking model [user "one", assistant "ok", user "two"])
        status' @?= 200
        received large >>= (@?= 1)
        received small >>= (@?= 2)
        (_, _, _) <- send fixture (asking model [user "fresh"])
        received large >>= (@?= 2)

affinityOverRestart :: IO ()
affinityOverRestart = Temp.withSystemTempDirectory "relayer-state" \state -> FakeAPI.withFakeAPI [] \small -> FakeAPI.withFakeAPI [FakeAPI.refusal 429 "rate_limit_error" "slow down"] \large -> do
    let run = withAccounts (\configuration -> configuration{stateDirectory = state}) (\directory _ -> sequence [keyAccount directory small "small" 1 [(model, facts)], keyAccount directory large "large" 1000 [(model, facts)]])
        sends messages = run \fixture -> send fixture (asking model messages) >>= \(status, _, _) -> status @?= 200
    sends [user "one"]
    sends [user "one", assistant "ok", user "two"]
    received large >>= (@?= 1)
    received small >>= (@?= 2)

room :: IO ()
room = FakeAPI.withFakeAPI [] \small -> FakeAPI.withFakeAPI [] \large ->
    withAccounts id (\directory _ -> sequence [keyAccount directory small "small" 10 [(model, facts)], keyAccount directory large "large" 1000 [(model, facts)]]) \fixture -> do
        (_, headers, _) <- send fixture (streaming (asking model [user "hi"]))
        near (1010 / 3e-6) (number "x-relayer-room-tokens" headers)
        received large >>= (@?= 1)
        received small >>= (@?= 0)

contextWindow :: IO ()
contextWindow = FakeAPI.withFakeAPI [] \small -> FakeAPI.withFakeAPI [] \large ->
    withAccounts id (\directory _ -> sequence [keyAccount directory small "small" 10 [(model, facts{Facts.contextWindow = Just 100})], keyAccount directory large "large" 1000 [(model, facts)]]) \fixture -> do
        let long = Text.replicate 2000 "x"
        (status, headers, _) <- send fixture (streaming (asking model [user long]))
        status @?= 200
        near (1000 / 3e-6) (number "x-relayer-room-tokens" headers)
        header "x-relayer-context-window" headers @?= Just "200000"
        received small >>= (@?= 0)
        FakeAPI.withFakeAPI [] \tiny ->
            withAccounts id (\directory' _ -> sequence [keyAccount directory' tiny "tiny" 10 [(model, facts{Facts.contextWindow = Just 100})]]) \tinyFixture -> do
                (refused, _, answer) <- send tinyFixture (asking model [user long])
                refused @?= 400
                HUnit.assertBool (show answer) ("too long" `ByteString.Char8.isInfixOf` ByteString.Lazy.Char8.toStrict answer)
                received tiny >>= (@?= 0)

measurement :: IO ()
measurement = withAccounts id (\directory _ -> sequence [subscriptionAccount directory "sub" 0.1 [(model, facts)]]) \fixture -> do
    (status, first, _) <- send fixture (asking model [user "echo one"])
    status @?= 200
    header "x-relayer-room-tokens" first @?= Nothing
    (_, second, _) <- send fixture (asking model [user "echo one", assistant "one", user "echo two"])
    header "x-relayer-room-tokens" second @?= Just "440"
    header "x-relayer-refill-tokens-per-hour" second @?= Just "10"
    header "x-relayer-context-window" second @?= Just "200000"
    Maybe.isNothing (header "anthropic-ratelimit-unified-5h-utilization" second) @?= True
    usage <- withManager \manager -> do
        request <- HTTP.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/usage?model=" <> Text.unpack model)
        HTTP.responseBody <$> HTTP.httpLbs request{HTTP.requestHeaders = [("x-api-key", "test-key")]} manager
    [(one ! "account", one ! "windows" ! "5h" ! "resetsAt") | one <- Maybe.fromMaybe [] (Aeson.decode usage)] @?= [("sub", Aeson.Number 4102444800)]

agy :: IO ()
agy = withAccounts id (\_ _ -> pure [Account.Description{name = "agy", models = Account.Listed (Map.singleton "claude-agy-test" facts{Facts.slug = Just "gemini-test"}), source = Account.AntigravitySource{stateDirectory = Nothing, command = Nothing}}]) \fixture -> do
    (status, message) <- ask fixture (withEffort "low" (asking "claude-agy-test" [user "echo hello"]))
    status @?= 200
    replyText message @?= "hello"
    logged <- logLines fixture
    HUnit.assertBool (show logged) ("MODEL gemini-test-low" `elem` logged)

unserved :: IO ()
unserved = withAccounts id (\_ configuration -> pure (subscriptions configuration)) \fixture -> do
    (status, answer) <- ask fixture (asking "mistral-test" [user "hi"])
    status @?= 404
    answer ! "error" ! "type" @?= "not_found_error"

login :: IO ()
login = withAccounts id (\directory _ -> pure (map (account directory) ["one", "two"])) \fixture -> do
    let place name = writeFile (FilePath.takeDirectory fixture.logFile </> name <> "-token")
        asked = fst <$> ask fixture (conversation [user "echo hello"])
    asked >>= (@?= 502)
    place "one" ""
    asked >>= (@?= 502)
    launches fixture >>= (@?= 0) . length
    place "two" "token-two\n"
    asked >>= (@?= 200)
    launches fixture >>= (@?= 1) . length
  where
    account directory name = Account.Description{name = Text.pack name, models = Account.Prefixed "claude-", source = Account.ClaudeCodeSource{stateDirectory = Nothing, command = Nothing, oauthTokenFile = Just (directory </> name <> "-token")}}
