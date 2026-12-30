-- | OpenAI's APIs on both sides: programs that speak them, over any kind of account, and accounts that speak them, with a stand-in for the API.
module OpenAISpec (tests) where

import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import FakeAPI qualified
import Fixture
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Relayer.Account qualified as Account
import Relayer.Dialect (Dialect (..))
import Relayer.Facts qualified as Facts
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "OpenAI's APIs"
        [ HUnit.testCase "a program of any API is answered by an account of any, whole and streamed" anyOverAny
        , HUnit.testCase "a program of OpenAI's APIs is answered by the subscriptions" subscribed
        , HUnit.testCase "a picture, a call and its result reach an account of any API" translated
        , HUnit.testCase "a request reaches an API that speaks its dialect as it came, and the usage that is asked for besides is kept from the program" asItCame
        , HUnit.testCase "an account is asked only for the models that its API lists, and the list has them all" listed
        , HUnit.testCase "an account that is out of credit passes the request on to the next of its kind" failover
        , HUnit.testCase "a key's spending is what the API says that an answer cost" spending
        , HUnit.testCase "tools of a namespace and tools that take any text come back as what they are" specialTools
        , HUnit.testCase "an answer that is cut off says so" cutOff
        , HUnit.testCase "reasoning that another organisation encrypted is left out when the API refuses it" foreignReasoning
        , HUnit.testCase "a request that depends on a response that was kept is refused with the reason" stateful
        ]

-- | A stand-in for an API that speaks as OpenAI's do: its address, and the path and body of each request, oldest first.
data OpenAI = OpenAI {address :: Text, asked :: IO [(Text, Aeson.Value)]}

-- | A status and the events or the JSON of an answer.
data Answer = Events [Aeson.Value] | Whole Int Aeson.Value

-- | Runs the action with a stand-in that has the models, and gives the answers in turn.
withOpenAI :: [Text] -> [Answer] -> (OpenAI -> IO a) -> IO a
withOpenAI models answers action = do
    waiting <- STM.newTVarIO answers
    requests <- STM.newTVarIO []
    let application came respond = case Wai.pathInfo came of
            ["models"] -> respond (Wai.responseLBS HTTP.status200 [] (Aeson.encode (Aeson.object ["data" .= [Aeson.object ["id" .= model] | model <- models]])))
            path -> do
                body <- Maybe.fromMaybe Aeson.Null . Aeson.decode <$> Wai.strictRequestBody came
                answer <- STM.atomically do
                    STM.modifyTVar' requests ((Text.intercalate "/" path, body) :)
                    STM.stateTVar waiting \case
                        next : rest -> (next, rest)
                        [] -> (Whole 500 Aeson.Null, [])
                respond case answer of
                    Whole code reply -> Wai.responseLBS (HTTP.mkStatus code "") [("content-type", "application/json")] (Aeson.encode reply)
                    Events events -> Wai.responseLBS HTTP.status200 [("content-type", "text/event-stream")] (foldMap line events <> "data: [DONE]\n\n")
        line event = "data: " <> Aeson.encode event <> "\n\n"
    Warp.testWithApplication (pure application) \port -> action OpenAI{address = "http://127.0.0.1:" <> Text.pack (show port), asked = reverse <$> STM.readTVarIO requests}

typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
typed kind fields = Aeson.object (("type" .= kind) : fields)

items :: Aeson.Value -> [Aeson.Value]
items = \case
    Aeson.Array values -> Foldable.toList values
    _ -> []

-- | The chunks of a chat completion with the deltas.
chunks :: Text -> [[(Aeson.Key, Aeson.Value)]] -> [(Aeson.Key, Aeson.Value)] -> Answer
chunks reason deltas usage = Events ([chunk [choice (Aeson.object delta) Aeson.Null] [] | delta <- deltas] <> [chunk [choice (Aeson.object []) (Aeson.String reason)] [], chunk [] ["usage" .= Aeson.object (["prompt_tokens" .= (100 :: Int), "completion_tokens" .= (5 :: Int), "prompt_tokens_details" .= Aeson.object ["cached_tokens" .= (70 :: Int)]] <> usage)]])
  where
    chunk choices fields = Aeson.object (["id" .= ("chatcmpl-1" :: Text), "model" .= ("m" :: Text), "choices" .= (choices :: [Aeson.Value])] <> fields)
    choice delta finish = Aeson.object ["index" .= (0 :: Int), "delta" .= (delta :: Aeson.Value), "finish_reason" .= (finish :: Aeson.Value)]

saying :: Answer
saying = chunks "stop" [["reasoning_content" .= ("Hm." :: Text)], ["content" .= ("o" :: Text)], ["content" .= ("k" :: Text)]] []

-- | The events of a response that says ok.
responding :: Answer
responding =
    Events
        [ typed "response.created" ["response" .= Aeson.object ["id" .= ("resp_1" :: Text)]]
        , typed "response.output_item.added" ["output_index" .= (0 :: Int), "item" .= item]
        , typed "response.output_text.delta" ["output_index" .= (0 :: Int), "delta" .= ("ok" :: Text)]
        , typed "response.output_item.done" ["output_index" .= (0 :: Int), "item" .= item]
        , typed "response.completed" ["response" .= response]
        ]
  where
    item = typed "message" ["id" .= ("msg_1" :: Text), "role" .= ("assistant" :: Text), "content" .= [typed "output_text" ["text" .= ("ok" :: Text)]]]
    response = Aeson.object ["id" .= ("resp_1" :: Text), "status" .= ("completed" :: Text), "output" .= [item], "usage" .= Aeson.object ["input_tokens" .= (100 :: Int), "input_tokens_details" .= Aeson.object ["cached_tokens" .= (70 :: Int)], "output_tokens" .= (5 :: Int)]]

-- | An account of the API without a key, for the models that it lists.
local :: Text -> [Dialect] -> Text -> Account.Description
local name speaks baseUrl = Account.Description{name, models = Account.Prefixed "", source = Account.APISource{speaks, baseUrl, keyFile = Nothing, creditUsd = Nothing}}

withLocal :: [Account.Description] -> (Fixture -> IO a) -> IO a
withLocal descriptions = withAccounts id \_ _ -> pure descriptions

-- | An account of Anthropic's API for @claude-test@.
withMessages :: FakeAPI.FakeAPI -> (Fixture -> IO a) -> IO a
withMessages api = withAccounts id \directory _ -> do
    let keyFile = directory </> "key"
    writeFile keyFile "sk-test"
    pure [Account.Description{name = "key", models = Account.Listed (Map.singleton "claude-test" Facts.none), source = Account.APISource{speaks = [Messages], baseUrl = api.baseURL, keyFile = Just keyFile, creditUsd = Just 1}}]

-- | Posts to the endpoint, or gets it without a body.
request :: Fixture -> String -> Maybe Aeson.Value -> IO (Int, ByteString.Lazy.ByteString)
request fixture path body = withManager \manager -> do
    initial <- HTTP.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/" <> path)
    response <- HTTP.httpLbs initial{HTTP.method = maybe "GET" (const "POST") body, HTTP.requestHeaders = [("authorization", "Bearer test-key" :: ByteString)], HTTP.requestBody = HTTP.RequestBodyLBS (foldMap Aeson.encode body)} manager
    pure (HTTP.statusCode (HTTP.responseStatus response), HTTP.responseBody response)

-- | As 'request', for an answer that is JSON.
json :: Fixture -> String -> Maybe Aeson.Value -> IO (Int, Aeson.Value)
json fixture path = fmap (fmap (Maybe.fromMaybe Aeson.Null . Aeson.decode)) . request fixture path

-- | The JSON of the events of a stream.
eventsOf :: ByteString.Lazy.ByteString -> [Aeson.Value]
eventsOf = Maybe.mapMaybe (Aeson.decode Monad.<=< ByteString.Lazy.stripPrefix "data: ") . ByteString.Lazy.Char8.lines

chat, responses :: Text -> [Aeson.Value] -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
chat model messages fields = Aeson.object (["model" .= model, "messages" .= messages] <> fields)
responses model input fields = Aeson.object (["model" .= model, "input" .= input] <> fields)

anyOverAny :: IO ()
anyOverAny = do
    withOpenAI ["m"] (replicate 2 (Whole 200 message)) \api -> withLocal [local "messages" [Messages] api.address] \fixture -> Foldable.traverse_ (whole fixture "m") ["chat/completions", "responses"]
    FakeAPI.withFakeAPI [] \api -> withMessages api \fixture -> Foldable.traverse_ (streamed fixture "claude-test") ["chat/completions", "responses"]
    withOpenAI ["m"] (replicate 3 saying) \api -> withLocal [local "chat" [ChatCompletions] api.address] \fixture -> Foldable.traverse_ (whole fixture "m") ["messages", "responses"] >> streamed fixture "m" "responses"
    withOpenAI ["m"] (replicate 3 responding) \api -> withLocal [local "responses" [Responses] api.address] \fixture -> Foldable.traverse_ (whole fixture "m") ["messages", "chat/completions"] >> streamed fixture "m" "chat/completions"
  where
    message = typed "message" ["id" .= ("msg_1" :: Text), "role" .= ("assistant" :: Text), "model" .= ("m" :: Text), "content" .= [typed "text" ["text" .= ("ok" :: Text)]], "stop_reason" .= ("end_turn" :: Text), "usage" .= Aeson.object ["input_tokens" .= (5 :: Int), "output_tokens" .= (1 :: Int)]]
    asking model fields = \case
        "responses" -> responses model [user "hi"] fields
        "messages" -> withModel model (conversation [user "hi"])
        _ -> chat model [user "hi"] fields
    whole :: Fixture -> Text -> String -> IO ()
    whole fixture model path = do
        (status, answer) <- json fixture path (Just (asking model [] path))
        (path, status) @?= (path, 200)
        case path of
            "messages" -> replyText answer @?= "ok"
            "responses" -> [part ! "text" | item <- items (answer ! "output"), item ! "type" == "message", part <- items (item ! "content")] @?= ["ok"]
            _ -> [choice ! "message" ! "content" | choice <- items (answer ! "choices")] @?= ["ok"]
    streamed :: Fixture -> Text -> String -> IO ()
    streamed fixture model path = do
        events <- eventsOf . snd <$> request fixture path (Just (asking model ["stream" .= True] path))
        case path of
            "responses" -> do
                [event ! "sequence_number" | event <- events] @?= map Aeson.toJSON [0 .. length events - 1]
                mconcat [text | event <- events, event ! "type" == "response.output_text.delta", Aeson.String text <- [event ! "delta"]] @?= "ok"
                (last events ! "type", last events ! "response" ! "status") @?= ("response.completed", "completed")
            _ -> do
                mconcat [text | event <- events, choice <- items (event ! "choices"), Aeson.String text <- [choice ! "delta" ! "content"]] @?= "ok"
                [reason | event <- events, choice <- items (event ! "choices"), let { reason = choice ! "finish_reason" }, reason /= Aeson.Null] @?= ["stop"]

subscribed :: IO ()
subscribed = withFixture id \fixture -> Monad.forM_ ["claude-test", "gemini-test"] \model -> do
    (chatStatus, completion) <- json fixture "chat/completions" (Just (chat model [user "echo hi"] []))
    (model, chatStatus, [choice ! "message" ! "content" | choice <- items (completion ! "choices")]) @?= (model, 200, ["hi"])
    (_, stream) <- request fixture "responses" (Just (responses model [user "echo ho"] ["stream" .= True]))
    mconcat [text | event <- eventsOf stream, event ! "type" == "response.output_text.delta", Aeson.String text <- [event ! "delta"]] @?= "ho"

translated :: IO ()
translated = do
    FakeAPI.withFakeAPI [] \api -> withMessages api \fixture -> do
        (status, _) <- json fixture "chat/completions" (Just (chat "claude-test" chatHistory ["tools" .= [typed "function" ["function" .= weather "parameters"]]]))
        status @?= 200
        [body] <- api.received
        body ! "system" @?= "be brief"
        [[block ! "type" | block <- items (message ! "content")] | message <- items (body ! "messages")] @?= [["text", "image"], ["tool_use"], ["tool_result"]]
        [block ! "source" ! "data" | message <- items (body ! "messages"), block <- items (message ! "content"), block ! "type" == "image"] @?= ["aGk="]
        [tool ! "input_schema" | tool <- items (body ! "tools")] @?= [schema]
    withOpenAI ["m"] [saying] \api -> withLocal [local "chat" [ChatCompletions] api.address] \fixture -> do
        (status, _) <- json fixture "responses" (Just (responses "m" responsesHistory ["instructions" .= ("be brief" :: Text), "tools" .= [weatherTool]]))
        status @?= 200
        [(path, body)] <- api.asked
        path @?= "chat/completions"
        [message ! "role" | message <- items (body ! "messages")] @?= ["system", "user", "assistant", "tool"]
        [part ! "image_url" ! "url" | message <- items (body ! "messages"), part <- items (message ! "content"), part ! "type" == "image_url"] @?= [Aeson.String picture]
        [message ! "tool_call_id" | message <- items (body ! "messages"), message ! "role" == "tool"] @?= ["call_1"]
        [tool ! "function" ! "parameters" | tool <- items (body ! "tools")] @?= [schema]
  where
    picture = "data:image/png;base64,aGk=" :: Text
    schema = Aeson.object ["type" .= ("object" :: Text)]
    weather field = Aeson.object ["name" .= ("get_weather" :: Text), field .= schema]
    weatherTool = typed "function" ["name" .= ("get_weather" :: Text), "parameters" .= schema]
    said role content = Aeson.object ["role" .= (role :: Text), "content" .= (content :: Aeson.Value)]
    chatHistory =
        [ said "system" "be brief"
        , said "user" (Aeson.toJSON [typed "text" ["text" .= ("What is it?" :: Text)], typed "image_url" ["image_url" .= Aeson.object ["url" .= picture]]])
        , Aeson.object ["role" .= ("assistant" :: Text), "content" .= Aeson.Null, "tool_calls" .= [typed "function" ["id" .= ("call_1" :: Text), "function" .= Aeson.object ["name" .= ("get_weather" :: Text), "arguments" .= ("{}" :: Text)]]]]
        , Aeson.object ["role" .= ("tool" :: Text), "tool_call_id" .= ("call_1" :: Text), "content" .= ("snow" :: Text)]
        ]
    responsesHistory =
        [ said "user" (Aeson.toJSON [typed "input_text" ["text" .= ("What is it?" :: Text)], typed "input_image" ["image_url" .= picture]])
        , typed "function_call" ["call_id" .= ("call_1" :: Text), "name" .= ("get_weather" :: Text), "arguments" .= ("{}" :: Text)]
        , typed "function_call_output" ["call_id" .= ("call_1" :: Text), "output" .= ("snow" :: Text)]
        ]

asItCame :: IO ()
asItCame = withOpenAI ["m"] [saying, saying] \api -> withLocal [local "chat" [ChatCompletions] api.address] \fixture -> do
    let body = chat "m" [user "hi"] ["stream" .= True, "seed" .= (4 :: Int)]
        counting = chat "m" [user "hi"] ["stream" .= True, "seed" .= (4 :: Int), "stream_options" .= Aeson.object ["include_usage" .= True]]
        usages stream = [event ! "usage" | event <- eventsOf stream, event ! "usage" /= Aeson.Null]
    (_, plain) <- request fixture "chat/completions" (Just body)
    usages plain @?= []
    (_, counted) <- request fixture "chat/completions" (Just counting)
    length (usages counted) @?= 1
    map snd <$> api.asked >>= (@?= [counting, counting])

listed :: IO ()
listed = withOpenAI ["barley", "rye"] [saying] \one -> withOpenAI ["rye", "goat"] [saying] \two -> withLocal [local "one" [ChatCompletions] one.address, local "two" [ChatCompletions] two.address] \fixture -> do
    (_, models) <- json fixture "models" Nothing
    [model ! "id" | model <- items (models ! "data")] @?= ["barley", "goat", "rye"]
    fst <$> json fixture "chat/completions" (Just (chat "goat" [user "hi"] [])) >>= (@?= 200)
    fst <$> json fixture "chat/completions" (Just (chat "oats" [user "hi"] [])) >>= (@?= 404)
    (,) <$> (length <$> one.asked) <*> (length <$> two.asked) >>= (@?= (0, 1))

failover :: IO ()
failover = withOpenAI ["m"] [Whole 402 (Aeson.object [])] \empty -> withOpenAI ["m"] [saying] \full -> withLocal [local "empty" [ChatCompletions] empty.address, local "full" [ChatCompletions] full.address] \fixture -> do
    (status, reply) <- ask fixture (withModel "m" (conversation [user "hi"]))
    (status, replyText reply) @?= (200, "ok")
    length <$> empty.asked >>= (@?= 1)

spending :: IO ()
spending = withOpenAI ["m"] [chunks "stop" [["content" .= ("ok" :: Text)]] ["cost" .= (0.5 :: Double)]] \api ->
    withLocal [(local "key" [ChatCompletions] api.address){Account.source = Account.APISource{speaks = [ChatCompletions], baseUrl = api.address, keyFile = Nothing, creditUsd = Just 2}}] \fixture -> do
        _ <- request fixture "chat/completions" (Just (chat "m" [user "hi"] ["stream" .= True]))
        (_, usage) <- json fixture "usage" Nothing
        [account ! "windows" ! "credit" ! "utilization" | account <- items usage] @?= [Aeson.toJSON (0.25 :: Double)]

specialTools :: IO ()
specialTools = FakeAPI.withFakeAPI [FakeAPI.message "tool_use" [FakeAPI.callBlock "call_1" "farm__feed" "{\"animal\":\"goat\"}", FakeAPI.callBlock "call_2" "patch" "{\"input\":\"nine sacks\"}"]] \api -> withMessages api \fixture -> do
    let function = typed "function" ["name" .= ("feed" :: Text), "parameters" .= Aeson.object ["type" .= ("object" :: Text)]]
        tools = [typed "namespace" ["name" .= ("farm" :: Text), "tools" .= [function]], typed "custom" ["name" .= ("patch" :: Text)], typed "web_search" []]
    (_, stream) <- request fixture "responses" (Just (responses "claude-test" [user "hi"] ["tools" .= tools, "stream" .= True]))
    [body] <- api.received
    [tool ! "name" | tool <- items (body ! "tools")] @?= ["farm__feed", "patch"]
    let done = [event ! "item" | event <- eventsOf stream, event ! "type" == "response.output_item.done"]
    [(item ! "type", item ! "namespace", item ! "name", item ! "arguments", item ! "input") | item <- done] @?= [("function_call", "farm", "feed", "{\"animal\":\"goat\"}", Aeson.Null), ("custom_tool_call", Aeson.Null, "patch", Aeson.Null, "nine sacks")]
    (last (eventsOf stream) ! "response" ! "output") @?= Aeson.toJSON done

cutOff :: IO ()
cutOff = withOpenAI ["m"] (replicate 2 (chunks "length" [["content" .= ("nine" :: Text)]] [])) \api -> withLocal [local "chat" [ChatCompletions] api.address] \fixture -> do
    (_, whole) <- json fixture "responses" (Just (responses "m" [user "hi"] []))
    (whole ! "status", whole ! "incomplete_details" ! "reason") @?= ("incomplete", "max_output_tokens")
    (_, stream) <- request fixture "responses" (Just (responses "m" [user "hi"] ["stream" .= True]))
    last (eventsOf stream) ! "type" @?= "response.incomplete"

foreignReasoning :: IO ()
foreignReasoning = withOpenAI ["m"] (concat (replicate 2 [Whole 400 (Aeson.object ["error" .= Aeson.object ["code" .= ("invalid_encrypted_content" :: Text), "message" .= ("no" :: Text)]]), responding])) \api -> withLocal [local "openai" [Responses, ChatCompletions] api.address] \fixture -> do
    let sealed = typed "reasoning" ["id" .= ("rs_1" :: Text), "summary" .= ([] :: [Text]), "encrypted_content" .= ("sealed" :: Text)]
        kinds body = [item ! "type" | item <- items (body ! "input"), item ! "type" == "reasoning"]
    (raw, _) <- request fixture "responses" (Just (responses "m" [user "hi", sealed, assistant "ho", user "hi"] ["stream" .= True]))
    raw @?= 200
    let thinking = typed "thinking" ["thinking" .= ("" :: Text), "signature" .= ByteString.Lazy.Char8.unpack (Aeson.encode sealed)]
    (status, _) <- ask fixture (withModel "m" (conversation [user "hi", Aeson.object ["role" .= ("assistant" :: Text), "content" .= [thinking, typed "text" ["text" .= ("ho" :: Text)]]], user "hi"]))
    status @?= 200
    map (length . kinds . snd) <$> api.asked >>= (@?= [1, 0, 1, 0])

stateful :: IO ()
stateful = withLocal [] \fixture -> do
    (status, reply) <- json fixture "responses" (Just (responses "m" [user "hi"] ["previous_response_id" .= ("resp_1" :: Text)]))
    status @?= 400
    HUnit.assertBool "says why" (case reply ! "error" ! "message" of Aeson.String why -> "previous_response_id" `List.isInfixOf` Text.unpack why; _ -> False)
