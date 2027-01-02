-- | A ChatGPT account, against a stand-in on a local port for OpenAI's login and for the Responses API that Codex asks.
module ChatGPTSpec (tests) where

import Codec.Compression.Zstd qualified as Zstd
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time.Clock.POSIX qualified as POSIX
import Fixture
import Network.HTTP.Client qualified as Client
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Relayer.Account qualified as Account
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.Posix.Files qualified as Files
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "ChatGPT"
        [ HUnit.testCase "a request is answered on the plan of Codex's login, under relayer's own name and with nothing that wasn't asked, and an account without its login is passed over" signedIn
        , HUnit.testCase "an access token that expires is refreshed, each time with the newest refresh token, and the rest of Codex's file stays" refreshed
        , HUnit.testCase "a login that can't be refreshed is a 401 that says to log in" lapsed
        , HUnit.testCase "the reasoning, the words and the calls of an answer go back as they came, with the results and a picture" conversing
        , HUnit.testCase "a sound is a data URL that says what it is" hearing
        , HUnit.testCase "when the sounds have no more room the oldest are a line of text, and so is one that is too long" crowded
        , HUnit.testCase "the plan's usage windows are those of the answer's headers" windowed
        , HUnit.testCase "a call that is said to be running has two outputs, and the wait tool isn't declared" late
        , HUnit.testCase "a model's context window and efforts are what OpenAI says" described
        , HUnit.testCase "a limit that a stream tells before the model has said anything is a 429" limited
        ]

-- | What was asked of the API: the headers and the JSON of each request, oldest first, and the refresh tokens that were used.
data OpenAI = OpenAI {address :: Text, lifetime :: Int, asked :: IO [([HTTP.Header], Aeson.Value)], refreshes :: IO [Text]}

-- | Runs the action with a stand-in whose access tokens live so many seconds (and can't be refreshed if that is less than none), and which answers with the events in turn.
withOpenAI :: Int -> [[Aeson.Value]] -> (OpenAI -> IO a) -> IO a
withOpenAI lifetime replies action = do
    waiting <- STM.newTVarIO replies
    requests <- STM.newTVarIO []
    used <- STM.newTVarIO []
    let application request respond = do
            body <- ByteString.Lazy.toStrict <$> Wai.strictRequestBody request
            case Wai.pathInfo request of
                ["oauth", "token"] -> do
                    let refreshToken = maybe "" textOf (Aeson.decodeStrict body >>= Just . (! "refresh_token"))
                    count <- STM.atomically (STM.modifyTVar' used (refreshToken :) >> length <$> STM.readTVar used)
                    granted <- tokens count lifetime
                    respond (Wai.responseLBS (if lifetime < 0 then HTTP.status400 else HTTP.status200) [] (Aeson.encode granted))
                ["responses"] -> do
                    let json = case Zstd.decompress body of
                            Zstd.Decompress plain -> Maybe.fromMaybe Aeson.Null (Aeson.decodeStrict plain)
                            _ -> Aeson.Null
                    events <- STM.atomically do
                        STM.modifyTVar' requests ((Wai.requestHeaders request, json) :)
                        STM.stateTVar waiting \case
                            next : rest -> (next, rest)
                            [] -> (answer [message "final_answer" "ok"], [])
                    respond (Wai.responseStream HTTP.status200 ([("content-type", "text/event-stream")] <> windowHeaders) \write flush -> Monad.forM_ events \event -> write (Builder.byteString ("event: x\ndata: " <> ByteString.Lazy.toStrict (Aeson.encode event) <> "\n\n")) >> flush)
                ["models"] | Wai.rawQueryString request == "?client_version=99.0.0" -> respond (Wai.responseLBS HTTP.status200 [] (Aeson.encode (Aeson.object ["models" .= [Aeson.object ["slug" .= ("gpt-test" :: Text), "context_window" .= (272000 :: Int), "supported_reasoning_levels" .= [Aeson.object ["effort" .= ("low" :: Text)]]]]])))
                _ -> respond (Wai.responseLBS HTTP.status404 [] "")
    Warp.testWithApplication (pure application) \port -> action OpenAI{address = "http://127.0.0.1:" <> Text.pack (show port), lifetime, asked = reverse <$> STM.readTVarIO requests, refreshes = reverse <$> STM.readTVarIO used}

windowHeaders :: [HTTP.Header]
windowHeaders = [("x-codex-primary-used-percent", "12.5"), ("x-codex-primary-window-minutes", "300"), ("x-codex-primary-reset-at", "4102444800"), ("x-codex-secondary-used-percent", "40"), ("x-codex-secondary-window-minutes", "10080"), ("x-codex-secondary-reset-at", "4102444800")]

-- | The tokens that are granted after so many refreshes, of which the access token lives so many seconds.
tokens :: Int -> Int -> IO Aeson.Value
tokens count lifetime = do
    now <- POSIX.getPOSIXTime
    pure (Aeson.object ["access_token" .= accessToken count (floor now + lifetime), "refresh_token" .= ("refresh-" <> Text.pack (show count))])
  where
    accessToken :: Int -> Int -> Text
    accessToken number expires = Text.intercalate "." ["access-" <> Text.pack (show number), Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64URLUnpadded (ByteString.Lazy.toStrict (Aeson.encode (Aeson.object ["exp" .= expires])))), "signature"]

textOf :: Aeson.Value -> Text
textOf = \case
    Aeson.String text -> text
    _ -> ""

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

withPlan :: OpenAI -> (Fixture -> IO a) -> IO a
withPlan openAI = withAccounts id \directory _ -> do
    Aeson.Object granted <- tokens 0 openAI.lifetime
    Aeson.encodeFile (directory </> "login") (Aeson.object ["auth_mode" .= ("chatgpt" :: Text), "tokens" .= Aeson.Object (Aeson.KeyMap.insert "account_id" "account-1" granted)])
    pure (map (\name -> Account.Description{name, models = Account.Prefixed "gpt-", source = Account.ChatGPTSource{loginFile = directory </> Text.unpack name, baseUrl = openAI.address, issuer = openAI.address}}) ["missing", "login"])

asking :: [Aeson.Value] -> Aeson.Value
asking = withModel "gpt-test" . withEffort "high" . withTools . conversation

signedIn :: IO ()
signedIn = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> do
    (status, reply) <- ask fixture (asking [user "hi"])
    (status, replyText reply) @?= (200, "ok")
    reply ! "usage" @?= Aeson.object ["input_tokens" .= (10 :: Int), "cache_read_input_tokens" .= (70 :: Int), "cache_creation_input_tokens" .= (20 :: Int), "output_tokens" .= (5 :: Int)]
    openAI.asked >>= \case
        [(headers, body)] -> do
            bearerOf headers @?= "access-0"
            (lookup "chatgpt-account-id" headers, lookup "originator" headers) @?= (Just "account-1", Just "eridu-relayer")
            HUnit.assertBool (show headers) (maybe False ("eridu-relayer/" `ByteString.isPrefixOf`) (lookup "user-agent" headers))
            HUnit.assertBool "a cache key" (not (Text.null (textOf (body ! "prompt_cache_key"))))
            body
                @?= Aeson.object
                    [ "model" .= ("gpt-test" :: Text)
                    , "input" .= [said "developer" "be brief", said "user" "hi"]
                    , "tools" .= [typed "function" ["name" .= (tool ! "name"), "description" .= (tool ! "description"), "parameters" .= (tool ! "input_schema"), "strict" .= False] | Aeson.Array declared <- [asking [] ! "tools"], tool <- foldr (:) [] declared]
                    , "reasoning" .= Aeson.object ["summary" .= ("auto" :: Text), "effort" .= ("high" :: Text)]
                    , "include" .= ["reasoning.encrypted_content" :: Text]
                    , "prompt_cache_key" .= (body ! "prompt_cache_key")
                    , "store" .= False
                    , "stream" .= True
                    ]
        other -> HUnit.assertFailure (show other)
    openAI.refreshes >>= (@?= [])

bearerOf :: [HTTP.Header] -> Text
bearerOf = maybe "" (Text.takeWhile (/= '.') . Text.drop 7 . Text.Encoding.decodeUtf8) . lookup "authorization"

said :: Text -> Text -> Aeson.Value
said role text = typed "message" ["role" .= role, "content" .= [typed "input_text" ["text" .= text]]]

refreshed :: IO ()
refreshed = withOpenAI 0 [] \openAI -> withPlan openAI \fixture -> do
    let file = FilePath.takeDirectory fixture.logFile </> "login"
    Monad.replicateM_ 2 (ask fixture (asking [user "hi"]))
    openAI.refreshes >>= (@?= ["refresh-0", "refresh-1"])
    map (bearerOf . fst) <$> openAI.asked >>= (@?= ["access-1", "access-2"])
    kept <- Maybe.fromMaybe Aeson.Null <$> Aeson.decodeFileStrict file
    (kept ! "auth_mode", kept ! "tokens" ! "refresh_token", kept ! "tokens" ! "account_id") @?= ("chatgpt", "refresh-2", "account-1")
    mode <- Files.fileMode <$> Files.getFileStatus file
    Files.intersectFileModes mode Files.accessModes @?= Files.unionFileModes Files.ownerReadMode Files.ownerWriteMode

lapsed :: IO ()
lapsed = withOpenAI (-1) [] \openAI -> withPlan openAI \fixture -> do
    (status, reply) <- ask fixture (asking [user "hi"])
    status @?= 401
    HUnit.assertBool (show reply) ("codex login" `Text.isInfixOf` Text.pack (show (reply ! "error" ! "message")))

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

-- | Ogg Opus that lasts so many minutes, as far as its pages say.
lasting :: Int -> Aeson.Value
lasting minutes = typed "file" ["source" .= typed "base64" ["media_type" .= ("audio/ogg" :: Text), "data" .= (Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64 (page 0 <> "OpusHead" <> page (minutes * 60 * 48000))) :: Text)]]
  where
    page :: Int -> ByteString.ByteString
    page end = "OggS\0\0" <> ByteString.Lazy.toStrict (Builder.toLazyByteString (Builder.int64LE (fromIntegral end)))

crowded :: IO ()
crowded = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> do
    let heard sounds = do
            _ <- ask fixture (asking [Aeson.object ["role" .= ("user" :: Text), "content" .= [sound]] | sound <- sounds])
            map (\item -> (item ! "content")) . drop 1 <$> replayedInput openAI >>= pure . map (Text.isInfixOf "input_audio" . Text.pack . show)
    heard (map lasting [10, 10, 3]) >>= (@?= [True, True, True])
    heard (map lasting [10, 10, 4]) >>= (@?= [False, False, True])
    heard (map lasting [10, 10, 4, 15]) >>= (@?= [False, False, True, True])
    heard (map lasting [21, 20]) >>= (@?= [False, True])

windowed :: IO ()
windowed = withOpenAI 3600 [] \openAI -> withPlan openAI \fixture -> withManager \manager -> do
    _ <- ask fixture (asking [user "hi"])
    request <- Client.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/usage?model=gpt-test")
    response <- Client.httpLbs request{Client.requestHeaders = [("x-api-key", "test-key")]} manager
    let window used = Aeson.object ["utilization" .= (used :: Double), "resetsAt" .= (4102444800 :: Int)]
    Aeson.decode (Client.responseBody response) @?= Just [Aeson.object ["account" .= ("missing" :: Text), "windows" .= Aeson.object []], Aeson.object ["account" .= ("login" :: Text), "windows" .= Aeson.object ["5h" .= window 0.125, "7d" .= window 0.4]]]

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
limited = withOpenAI 3600 [[typed "response.created" ["response" .= Aeson.object ["id" .= ("resp_1" :: Text)]], typed "response.failed" ["response" .= Aeson.object ["error" .= Aeson.object ["code" .= ("rate_limit_exceeded" :: Text), "message" .= ("used up" :: Text)]]]]] \openAI -> withPlan openAI \fixture -> do
    (status, reply) <- ask fixture (asking [user "hi"])
    (status, reply ! "error" ! "type") @?= (429, "rate_limit_error")
