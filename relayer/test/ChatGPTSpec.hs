-- | A ChatGPT account, against a stand-in for OpenAI's login and Responses API on a local port.
module ChatGPTSpec (tests) where

import Codec.Compression.Zstd qualified as Zstd
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Fixture
import Network.HTTP.Client qualified as Client
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Relayer.Account qualified as Account
import Relayer.ChatGPT.Login qualified as Login
import Relayer.Configuration (Configuration (..))
import System.FilePath ((</>))
import System.Posix.Files qualified as Files
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "ChatGPT"
        [ HUnit.testCase "after a sign-in a request is answered on the plan, under relayer's own name, and an account without its login is passed over" signedIn
        , HUnit.testCase "a sign-in that isn't allowed, or that another page answers, writes no login" notAllowed
        , HUnit.testCase "an access token that expires is refreshed, each time with the newest refresh token" refreshed
        , HUnit.testCase "a login that can't be refreshed is a 401 that says to sign in" lapsed
        , HUnit.testCase "the reasoning, the words and the calls of an answer go back as they came, with the results and a picture" conversing
        , HUnit.testCase "a sound is a data URL that says what it is" hearing
        , HUnit.testCase "a call that is said to be running has two outputs, and the wait tool isn't declared" late
        , HUnit.testCase "a model's context window and efforts are what OpenAI says" described
        , HUnit.testCase "a limit that a stream tells before the model has said anything is a 429" limited
        ]

-- | What was asked of the API: the headers and the JSON of each request, oldest first, and the refresh tokens that were used.
data OpenAI = OpenAI {address :: Text, asked :: IO [([HTTP.Header], Aeson.Value)], refreshes :: IO [Text]}

-- | Runs the action with a stand-in whose access tokens live so many seconds (and can't be refreshed if that is less than none), and which answers with the events in turn.
withOpenAI :: Int -> [[Aeson.Value]] -> (OpenAI -> IO a) -> IO a
withOpenAI lifetime replies action = do
    waiting <- STM.newTVarIO replies
    requests <- STM.newTVarIO []
    used <- STM.newTVarIO []
    let application request respond = do
            body <- ByteString.Lazy.toStrict <$> Wai.strictRequestBody request
            case Wai.pathInfo request of
                ["api", "accounts", "oauth", "token"] -> do
                    let form = HTTP.parseSimpleQuery body
                        field name = maybe "" Text.Encoding.decodeUtf8 (lookup name form)
                    count <- STM.atomically do
                        Monad.when (field "grant_type" == "refresh_token") (STM.modifyTVar' used (field "refresh_token" :))
                        length <$> STM.readTVar used
                    respond . Wai.responseLBS (if lifetime < 0 && field "grant_type" == "refresh_token" then HTTP.status400 else HTTP.status200) [] . Aeson.encode $
                        Aeson.object
                            [ "access_token" .= ("access-" <> Text.pack (show count))
                            , "refresh_token" .= ("refresh-" <> Text.pack (show count))
                            , "expires_in" .= lifetime
                            , "scope" .= (if field "code" == "no-plan" then "openid" else "openid chatgpt.tokens.use.direct" :: Text)
                            ]
                ["responses"] -> do
                    let json = case Zstd.decompress body of
                            Zstd.Decompress plain -> Maybe.fromMaybe Aeson.Null (Aeson.decodeStrict plain)
                            _ -> Aeson.Null
                    events <- STM.atomically do
                        STM.modifyTVar' requests ((Wai.requestHeaders request, json) :)
                        STM.stateTVar waiting \case
                            next : rest -> (next, rest)
                            [] -> (answer [message "final_answer" "ok"], [])
                    respond (Wai.responseStream HTTP.status200 [("content-type", "text/event-stream")] \write flush -> Monad.forM_ events \event -> write (Builder.byteString ("event: x\ndata: " <> ByteString.Lazy.toStrict (Aeson.encode event) <> "\n\n")) >> flush)
                ["models"] -> respond (Wai.responseLBS HTTP.status200 [] (Aeson.encode (Aeson.object ["models" .= [Aeson.object ["slug" .= ("gpt-test" :: Text), "context_window" .= (272000 :: Int), "supported_reasoning_levels" .= [Aeson.object ["effort" .= ("low" :: Text)]]]]])))
                _ -> respond (Wai.responseLBS HTTP.status404 [] "")
    Warp.testWithApplication (pure application) \port -> action OpenAI{address = "http://127.0.0.1:" <> Text.pack (show port), asked = reverse <$> STM.readTVarIO requests, refreshes = reverse <$> STM.readTVarIO used}

typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
typed kind fields = Aeson.object (("type" .= kind) : fields)

message :: Text -> Text -> Aeson.Value
message phase text = typed "message" ["id" .= ("msg_1" :: Text), "role" .= ("assistant" :: Text), "status" .= ("completed" :: Text), "phase" .= phase, "content" .= [typed "output_text" ["text" .= text, "annotations" .= ([] :: [Text])]]]

reasoning :: Aeson.Value
reasoning = typed "reasoning" ["id" .= ("rs_1" :: Text), "summary" .= [typed "summary_text" ["text" .= ("Hm." :: Text)]], "encrypted_content" .= ("sealed" :: Text)]

call :: Text -> Aeson.Value
call arguments = typed "function_call" ["id" .= ("fc_1" :: Text), "call_id" .= ("call_1" :: Text), "name" .= ("get_weather" :: Text), "arguments" .= arguments, "status" .= ("completed" :: Text)]

-- | The events of an answer that has the items.
answer :: [Aeson.Value] -> [Aeson.Value]
answer items = [typed "response.created" ["response" .= Aeson.object ["id" .= ("resp_1" :: Text)]]] <> concat (zipWith events [0 ..] items) <> [typed "response.completed" ["response" .= Aeson.object ["usage" .= usage]]]
  where
    usage = Aeson.object ["input_tokens" .= (100 :: Int), "input_tokens_details" .= Aeson.object ["cached_tokens" .= (70 :: Int), "cache_write_tokens" .= (20 :: Int)], "output_tokens" .= (5 :: Int)]
    events :: Int -> Aeson.Value -> [Aeson.Value]
    events index item = [event index "response.output_item.added" ["item" .= item]] <> deltas index item <> [event index "response.output_item.done" ["item" .= item]]
    event index kind fields = typed kind (("output_index" .= index) : fields)
    deltas index item = case item ! "type" of
        "reasoning" -> [event index "response.reasoning_summary_part.added" ["summary_index" .= (0 :: Int)], event index "response.reasoning_summary_text.delta" ["delta" .= ("Hm." :: Text)]]
        "message" -> [event index "response.output_text.delta" ["delta" .= text] | Aeson.Array parts <- [item ! "content"], part <- foldr (:) [] parts, let text = part ! "text"]
        _ -> [event index "response.function_call_arguments.delta" ["delta" .= (item ! "arguments")]]

-- | Signs in at the stand-in as a user whose browser ends on the callback with these fields besides the state.
signIn :: OpenAI -> FilePath -> [(Text, Text)] -> IO (Either Text ())
signIn openAI file fields = withManager \manager -> Login.signIn manager openAI.address file \shown -> do
    let query = HTTP.parseSimpleQuery (ByteString.Char8.dropWhile (/= '?') (Text.Encoding.encodeUtf8 shown))
        state = maybe "" Text.Encoding.decodeUtf8 (lookup "state" query)
    pure ("http://127.0.0.1:1455/auth/callback" <> Text.Encoding.decodeUtf8 (HTTP.renderSimpleQuery True [(Text.Encoding.encodeUtf8 name, Text.Encoding.encodeUtf8 value) | (name, value) <- ("state", state) : fields]) <> "\n")

allowed :: [(Text, Text)]
allowed = [("code", "good"), ("client_id", "oaiapp_1")]

withPlan :: OpenAI -> (Fixture -> IO a) -> IO a
withPlan openAI = withAccounts id \directory _ -> do
    signIn openAI (directory </> "login") allowed >>= (@?= Right ())
    pure (map (\name -> Account.Description{name, models = Account.Prefixed "gpt-", source = Account.ChatGPTSource{loginFile = directory </> Text.unpack name, baseUrl = openAI.address}}) ["missing", "login"])

asking :: [Aeson.Value] -> Aeson.Value
asking = withModel "gpt-test" . withEffort "high" . withTools . conversation

signedIn :: IO ()
signedIn = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> do
    (status, reply) <- ask fixture (asking [user "hi"])
    (status, replyText reply) @?= (200, "ok")
    reply ! "usage" @?= Aeson.object ["input_tokens" .= (10 :: Int), "cache_read_input_tokens" .= (70 :: Int), "cache_creation_input_tokens" .= (20 :: Int), "output_tokens" .= (5 :: Int)]
    openAI.asked >>= \case
        [(headers, body)] -> do
            lookup "authorization" headers @?= Just "Bearer access-0"
            HUnit.assertBool (show headers) (maybe False ("relayer/" `ByteString.isPrefixOf`) (lookup "user-agent" headers))
            (body ! "store", body ! "stream", body ! "reasoning" ! "effort") @?= (Aeson.Bool False, Aeson.Bool True, "high")
            body ! "input" @?= Aeson.toJSON [said "developer" "be brief", said "user" "hi"]
        other -> HUnit.assertFailure (show other)
    openAI.refreshes >>= (@?= [])

said :: Text -> Text -> Aeson.Value
said role text = typed "message" ["role" .= role, "content" .= [typed "input_text" ["text" .= text]]]

notAllowed :: IO ()
notAllowed = withOpenAI 3600 [] \openAI -> withAccounts id (\_ _ -> pure []) \fixture -> do
    let file = fixture.configuration.stateDirectory </> "login"
        refused fields = do
            signIn openAI file fields >>= either (const (pure ())) (\() -> HUnit.assertFailure "signed in")
            Files.fileExist file >>= (@?= False)
    refused [("error", "access_denied")]
    refused [("code", "no-plan"), ("client_id", "oaiapp_1")]
    refused [("code", "good")]
    withManager (\manager -> Login.signIn manager openAI.address file (\_ -> pure "http://127.0.0.1:1455/auth/callback?code=good&client_id=oaiapp_1&state=other")) >>= either (const (pure ())) (\() -> HUnit.assertFailure "signed in")
    signIn openAI file allowed >>= (@?= Right ())
    mode <- Files.fileMode <$> Files.getFileStatus file
    Files.intersectFileModes mode Files.accessModes @?= Files.unionFileModes Files.ownerReadMode Files.ownerWriteMode

refreshed :: IO ()
refreshed = withOpenAI 0 [] \openAI -> withPlan openAI \fixture -> do
    Monad.replicateM_ 2 (ask fixture (asking [user "hi"]))
    openAI.refreshes >>= (@?= ["refresh-0", "refresh-1"])
    map (lookup "authorization" . fst) <$> openAI.asked >>= (@?= [Just "Bearer access-1", Just "Bearer access-2"])

lapsed :: IO ()
lapsed = withOpenAI (-1) [] \openAI -> withPlan openAI \fixture -> do
    (status, reply) <- ask fixture (asking [user "hi"])
    status @?= 401
    HUnit.assertBool (show reply) ("sign-in" `Text.isInfixOf` Text.pack (show (reply ! "error" ! "message")))

conversing :: IO ()
conversing = withOpenAI 3600 [answer [reasoning, message "commentary" "Let me look.", call "{\"city\":\"Oslo\"}"]] \openAI -> withPlan openAI \fixture -> do
    (_, reply) <- ask fixture (asking [user "weather?"])
    reply ! "stop_reason" @?= "tool_use"
    map (! "input") (toolUses reply) @?= [Aeson.object ["city" .= ("Oslo" :: Text)]]
    let picture = typed "image" ["source" .= typed "base64" ["media_type" .= ("image/png" :: Text), "data" .= ("AAAA" :: Text)]]
    _ <- ask fixture (asking [user "weather?", saidBack reply, toolResultContent (Maybe.fromMaybe Aeson.Null (Maybe.listToMaybe (toolUses reply))) (Aeson.toJSON [typed "text" ["text" .= ("rain" :: Text)], picture])])
    map (lookup "session-id" . fst) <$> openAI.asked >>= \case
        [Just first, second] -> second @?= Just first
        other -> HUnit.assertFailure (show other)
    replayedInput openAI
        >>= ( @?=
                [ said "developer" "be brief"
                , said "user" "weather?"
                , reasoning
                , typed "message" ["role" .= ("assistant" :: Text), "status" .= ("completed" :: Text), "phase" .= ("commentary" :: Text), "content" .= [typed "output_text" ["text" .= ("Let me look." :: Text)]]]
                , typed "function_call" ["call_id" .= ("call_1" :: Text), "name" .= ("get_weather" :: Text), "arguments" .= ("{\"city\":\"Oslo\"}" :: Text), "status" .= ("completed" :: Text)]
                , typed "function_call_output" ["call_id" .= ("call_1" :: Text), "output" .= [typed "input_text" ["text" .= ("rain" :: Text)], typed "input_image" ["image_url" .= ("data:image/png;base64,AAAA" :: Text)]]]
                ]
            )

hearing :: IO ()
hearing = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> do
    let sound = typed "file" ["source" .= typed "base64" ["media_type" .= ("audio/ogg" :: Text), "data" .= ("T2dn" :: Text)]]
    (status, _) <- ask fixture (asking [Aeson.object ["role" .= ("user" :: Text), "content" .= [sound]]])
    status @?= 200
    replayedInput openAI >>= (@?= [said "developer" "be brief", typed "message" ["role" .= ("user" :: Text), "content" .= [typed "input_audio" ["audio_url" .= ("data:audio/ogg;base64,T2dn" :: Text)]]]])

late :: IO ()
late = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> do
    let use = typed "tool_use" ["id" .= ("call_1" :: Text), "name" .= ("get_weather" :: Text), "input" .= Aeson.object []]
        running = Aeson.object ["role" .= ("user" :: Text), "content" .= [typed "tool_result" ["tool_use_id" .= ("call_1" :: Text), "content" .= ("still looking" :: Text), "status" .= ("running" :: Text)]]]
        output text = typed "function_call_output" ["call_id" .= ("call_1" :: Text), "output" .= [typed "input_text" ["text" .= (text :: Text)]]]
    (status, _) <- ask fixture (withWait (asking [user "weather?", Aeson.object ["role" .= ("assistant" :: Text), "content" .= [use]], running, assistant "I'm on it.", toolResult use "rain"]))
    status @?= 200
    filter ((== "function_call_output") . (! "type")) <$> replayedInput openAI >>= (@?= [output "still looking", output "rain"])
    map (\(_, body) -> body ! "tools") <$> openAI.asked >>= \case
        [Aeson.Array tools] -> map (! "name") (foldr (:) [] tools) @?= ["get_weather"]
        other -> HUnit.assertFailure (show other)

-- | The input of the last request.
replayedInput :: OpenAI -> IO [Aeson.Value]
replayedInput openAI =
    openAI.asked >>= \requests -> case reverse requests of
        (_, body) : _ | Aeson.Array input <- body ! "input" -> pure (foldr (:) [] input)
        _ -> pure []

described :: IO ()
described = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> withManager \manager -> do
    let get name = do
            request <- Client.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/models/" <> name)
            response <- Client.httpLbs request{Client.requestHeaders = [("x-api-key", "test-key")]} manager
            pure (HTTP.statusCode (Client.responseStatus response), Maybe.fromMaybe Aeson.Null (Aeson.decode (Client.responseBody response)))
    (status, model) <- get "gpt-test"
    (status, model ! "max_input_tokens", model ! "capabilities" ! "effort" ! "low" ! "supported") @?= (200, Aeson.Number 272000, Aeson.Bool True)
    fst <$> get "gpt-other" >>= (@?= 404)
    fst <$> get "claude-test" >>= (@?= 404)

limited :: IO ()
limited = withOpenAI 3600 [[typed "response.created" ["response" .= Aeson.object ["id" .= ("resp_1" :: Text)]], typed "response.failed" ["response" .= Aeson.object ["error" .= Aeson.object ["code" .= ("subscription_sharing_usage_limit_exceeded" :: Text), "message" .= ("used up" :: Text)]]]]] \openAI -> withPlan openAI \fixture -> do
    (status, reply) <- ask fixture (asking [user "hi"])
    (status, reply ! "error" ! "type") @?= (429, "rate_limit_error")
