-- | relayer through its HTTP entry point, against a stand-in for Claude Code ("FakeClaude") that logs what it is run with and sent.
module RelayerSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Fixture
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as Types
import Relayer.Configuration (Configuration (..))
import ScriptSupport (writeScript)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Process qualified as Process
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "relayer"
        [ Tasty.testGroup "a message" messageTests
        , Tasty.testGroup "the mapping of requests to sessions" mappingTests
        , Tasty.testGroup "tools" toolTests
        , Tasty.testGroup "limits" limitTests
        , Tasty.testGroup "rejections" rejectionTests
        , Tasty.testGroup "gemini" geminiTests
        , Tasty.testGroup "the configuration file" configurationFileTests
        , Tasty.testGroup "failures" failureTests
        , Tasty.testGroup "the smoke script" smokeTests
        ]

messageTests :: [Tasty.TestTree]
messageTests =
    [ HUnit.testCase "a message is answered with the model's text, its stop reason and its usage as the API gives them" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (conversation [user "echo hello"])
        status @?= 200
        replyText message @?= "hello"
        message ! "role" @?= "assistant"
        message ! "type" @?= "message"
        message ! "stop_reason" @?= "end_turn"
        message ! "usage" ! "input_tokens" @?= Aeson.Number 10
        message ! "usage" ! "cache_creation_input_tokens" @?= Aeson.Number 20
        message ! "usage" ! "cache_read_input_tokens" @?= Aeson.Number 30
        message ! "usage" ! "output_tokens" @?= Aeson.Number 7
    , HUnit.testCase "a streamed message is the API's events, with the usage in the first and the stop reason in the last" $ withFixture id \fixture -> do
        (status, events) <- askStreaming fixture (conversation [user "echo hello"])
        status @?= 200
        map fst events @?= ["message_start", "content_block_start", "content_block_delta", "content_block_delta", "content_block_stop", "message_delta", "message_stop"]
        Text.concat [text | (_, event) <- events, Aeson.String text <- [event ! "delta" ! "text"]] @?= "hello"
        snd (Maybe.fromMaybe ("", Aeson.Null) (Maybe.listToMaybe events)) ! "message" ! "usage" ! "cache_read_input_tokens" @?= Aeson.Number 30
        snd (events !! 5) ! "delta" ! "stop_reason" @?= "end_turn"
        snd (events !! 5) ! "usage" ! "output_tokens" @?= Aeson.Number 7
    , HUnit.testCase "a refusal is the model's stop reason, not an error" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (conversation [user "refuse"])
        status @?= 200
        message ! "stop_reason" @?= "refusal"
        (_, events) <- askStreaming fixture (conversation [user "refuse"])
        [snd event ! "delta" ! "stop_reason" | event <- events, fst event == "message_delta"] @?= ["refusal"]
    , HUnit.testCase "the system prompt reaches Claude Code in full, a 400 KB one too, and the model and effort are its arguments" $ withFixture id \fixture -> do
        let request = conversation [user "echo hi"]
            big = Aeson.Object (Aeson.KeyMap.insert "system" (Aeson.String (Text.replicate 400000 "x")) (Aeson.KeyMap.insert "output_config" (Aeson.object ["effort" .= ("low" :: Text)]) (case request of Aeson.Object object -> object; _ -> mempty)))
        (status, message) <- ask fixture big
        status @?= 200
        replyText message @?= "hi"
        logged <- logLines fixture
        filter ("SYSTEM " `List.isPrefixOf`) logged @?= ["SYSTEM 400000 xxxxxxxxxxxxxxxxxxxx"]
        [started] <- launches fixture
        HUnit.assertBool started (all (`List.isInfixOf` started) ["--model=claude-test", "--effort=low", "--include-partial-messages"])
    ]

mappingTests :: [Tasty.TestTree]
mappingTests =
    [ HUnit.testCase "a request that extends the conversation sends only the new message into the session that is at it" $ withFixture id \fixture -> do
        (_, first) <- ask fixture (conversation [user "echo one"])
        replyText first @?= "one"
        (_, second) <- ask fixture (conversation [user "echo one", assistant "one", user "echo two"])
        replyText second @?= "two"
        (_, third) <- ask fixture (conversation [user "echo one", assistant "one", user "echo two", assistant "two", user "count"])
        replyText third @?= "lines=5"
        launches fixture >>= (@?= 1) . length
        inputs <- filter ("IN " `List.isPrefixOf`) <$> logLines fixture
        length inputs @?= 3
        HUnit.assertBool (inputs !! 1) ("echo two" `List.isInfixOf` (inputs !! 1) && not ("one" `List.isInfixOf` (inputs !! 1)))
    , HUnit.testCase "a conversation that no session is at starts one seeded with its history, which Claude Code resumes" $ withFixture id \fixture -> do
        (_, message) <- ask fixture (conversation [user "x", assistant "y", user "count"])
        replyText message @?= "lines=3"
        [started] <- launches fixture
        HUnit.assertBool started ("--resume=" `List.isInfixOf` started)
    , HUnit.testCase "a request that goes back in the conversation starts a session of its own" $ withFixture id \fixture -> do
        _ <- ask fixture (conversation [user "echo one"])
        _ <- ask fixture (conversation [user "echo one", assistant "one", user "echo two"])
        (_, message) <- ask fixture (conversation [user "echo one", assistant "one", user "count"])
        replyText message @?= "lines=3"
        launches fixture >>= (@?= 2) . length
    , HUnit.testCase "a client's echo that drops the thinking the model did is the same conversation" $ withFixture id \fixture -> do
        _ <- ask fixture (conversation [user "echo one"])
        let echoed = Aeson.object ["role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= ("hm" :: Text), "signature" .= ("s" :: Text)], Aeson.object ["type" .= ("text" :: Text), "text" .= ("one" :: Text)]]]
        (_, message) <- ask fixture (conversation [user "echo one", echoed, user "count"])
        replyText message @?= "lines=3"
        launches fixture >>= (@?= 1) . length
    , HUnit.testCase "a session whose process was stopped when idle is resumed from its transcript" $ withFixture (\c -> c{idleGrace = 0.05}) \fixture -> do
        _ <- ask fixture (conversation [user "echo one"])
        waitUntil (any ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture)
        terminated <- filter ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture
        (_, message) <- ask fixture (conversation [user "echo one", assistant "one", user "count"])
        replyText message @?= "lines=3"
        started <- launches fixture
        length started @?= 2
        HUnit.assertBool (started !! 1) (("--resume=" <> concatMap (drop (length ("TERMINATED " :: String))) (take 1 terminated)) `List.isInfixOf` (started !! 1))
    , HUnit.testCase "an idle session's cache is refreshed by forks that are stopped once started and leave no transcript, up to the limit, and the conversation goes on in the session" $ withFixture (\c -> c{idleGrace = 0.02, cacheLifetime = 1, refreshes = 2}) \fixture -> do
        _ <- ask fixture (conversation [user "echo one"])
        waitUntil ((>= 3) . length . filter ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture)
        started <- launches fixture
        length started @?= 3
        length (filter ("--fork-session" `List.isInfixOf`) started) @?= 2
        HUnit.assertBool (started !! 1) ("--resume=" `List.isInfixOf` (started !! 1))
        inputs <- filter ("IN " `List.isPrefixOf`) <$> logLines fixture
        length (filter ("only keeps the prompt cache warm" `List.isInfixOf`) inputs) @?= 2
        let projects = fixture.configuration.stateDirectory </> "claude" </> "projects"
        -- a fork says it was terminated before its transcript is removed
        waitUntil ((== 1) . length . concat <$> (Directory.listDirectory projects >>= traverse (Directory.listDirectory . (projects </>))))
        (_, message) <- ask fixture (conversation [user "echo one", assistant "one", user "count"])
        replyText message @?= "lines=3"
    , HUnit.testCase "a request that changes the effort starts the process again from the transcript" $ withFixture id \fixture -> do
        _ <- ask fixture (withEffort "low" (conversation [user "echo one"]))
        (_, message) <- ask fixture (withEffort "high" (conversation [user "echo one", assistant "one", user "count"]))
        replyText message @?= "lines=3"
        started <- launches fixture
        length started @?= 2
        HUnit.assertBool (started !! 0) ("--effort=low" `List.isInfixOf` (started !! 0))
        HUnit.assertBool (started !! 1) (all (`List.isInfixOf` (started !! 1)) ["--effort=high", "--resume="])
    , HUnit.testCase "a session whose process has died is replaced by one seeded with the conversation" $ withFixture id \fixture -> do
        _ <- ask fixture (conversation [user "echo one"])
        (status, message) <- ask fixture (conversation [user "echo one", assistant "one", user "die"])
        status @?= 200
        replyText message @?= "alive"
        launches fixture >>= (@?= 2) . length
    , HUnit.testCase "a client that goes away ends the session and removes its transcript, and its conversation starts again" $ withFixture id \fixture -> do
        withManager \manager -> do
            request <- HTTP.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/messages")
            let body = case conversation [user "drift"] of
                    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "stream" (Aeson.Bool True) object)
                    other -> other
            HTTP.withResponse request{HTTP.method = "POST", HTTP.requestHeaders = [("x-api-key", "test-key")], HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode body)} manager \response ->
                Monad.void (HTTP.brRead (HTTP.responseBody response))
        waitUntil (any ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture)
        let projects = fixture.configuration.stateDirectory </> "claude" </> "projects"
        waitUntil do
            files <- Directory.doesDirectoryExist projects >>= \exists -> if exists then Directory.listDirectory projects >>= fmap concat . traverse (Directory.listDirectory . (projects </>)) else pure []
            pure (null files)
    ]

toolTests :: [Tasty.TestTree]
toolTests =
    [ HUnit.testCase "a session that waits for a result is ended once the result has come with a message, which starts another" $ withFixture id \fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
        (_, called) <- ask fixture (withTools (conversation asked))
        let result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (toolUse called ! "id"), "content" .= ("still running" :: Text)], Aeson.object ["type" .= ("text" :: Text), "text" .= ("echo hello" :: Text)]]]
        (status, _) <- ask fixture (withTools (conversation (asked <> [saidBack called, result])))
        status @?= 200
        waitUntil (any ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture)
        launches fixture >>= (@?= 2) . length
    , HUnit.testCase "a tool call ends the response, and the next request's result goes to the session that waits for it" $ withFixture id \fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
        (status, called) <- ask fixture (withTools (conversation asked))
        status @?= 200
        called ! "stop_reason" @?= "tool_use"
        let use = toolUse called
        use ! "name" @?= "get_weather"
        use ! "input" @?= Aeson.object ["city" .= ("Paris" :: Text)]
        let echoed = Aeson.object ["role" .= ("assistant" :: Text), "content" .= (called ! "content")]
            result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id"), "content" .= ("sunny" :: Text)]]]
        (status', answered) <- ask fixture (withTools (conversation (asked <> [echoed, result])))
        status' @?= 200
        replyText answered @?= "got: sunny"
        answered ! "stop_reason" @?= "end_turn"
        started <- launches fixture
        length started @?= 1
        HUnit.assertBool (show started) (all (`List.isInfixOf` concat started) ["--permission-prompts=none", "--mcp-config=", "--allowed-tools=mcp__relayer"])
        logLines fixture >>= (HUnit.assertBool "the shim lists the request's tools" . elem "TOOLS get_weather")
    , HUnit.testCase "a streamed tool call is the API's events with the tool's name as the client declared it, and ends at its stop" $ withFixture id \fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
        (_, events) <- askStreaming fixture (withTools (conversation asked))
        map fst events @?= ["message_start", "content_block_start", "content_block_delta", "content_block_delta", "content_block_stop", "message_delta", "message_stop"]
        snd (events !! 1) ! "content_block" ! "name" @?= "get_weather"
        Text.concat [text | (_, event) <- events, Aeson.String text <- [event ! "delta" ! "partial_json"]] @?= "{\"city\":\"Paris\"}"
        snd (events !! 5) ! "delta" ! "stop_reason" @?= "tool_use"
    , HUnit.testCase "text beside the tool results is not what the session waits for, so the conversation starts a session of its own, which goes on with the turn" $ withFixture id \fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
        (_, called) <- ask fixture (withTools (conversation asked))
        let use = toolUse called
            echoed = Aeson.object ["role" .= ("assistant" :: Text), "content" .= (called ! "content")]
            result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id"), "content" .= ("sunny" :: Text)], Aeson.object ["type" .= ("text" :: Text), "text" .= ("also" :: Text)]]]
        (status, answered) <- ask fixture (withTools (conversation (asked <> [echoed, result])))
        status @?= 200
        replyText answered @?= "continued: sunny"
        launches fixture >>= (@?= 2) . length
    , HUnit.testCase "a conversation that no session is at and ends in tool results is seeded whole, and Claude Code goes on with the turn without being sent a message" $ withFixture id \fixture -> do
        let called = Aeson.object ["role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_1" :: Text), "name" .= ("get_weather" :: Text), "input" .= Aeson.object ["city" .= ("Paris" :: Text)]]]]
            result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_1" :: Text), "content" .= ("sunny" :: Text)]]]
        (status, answered) <- ask fixture (withTools (conversation [user "weather?", called, result]))
        status @?= 200
        replyText answered @?= "continued: sunny"
        answered ! "stop_reason" @?= "end_turn"
        logged <- logLines fixture
        HUnit.assertBool (show logged) ("CONTINUE" `elem` logged)
        filter ("IN " `List.isPrefixOf`) logged @?= []
        HUnit.assertBool (show logged) ("ENV CLAUDE_CODE_RESUME_INTERRUPTED_TURN_MAX_AGE_MS=0" `elem` logged)
    , HUnit.testCase "a result goes to the call it is for by the id of the model's tool_use, whatever arguments the CLI called the tool with" $ withFixture id \fixture -> do
        let asked = [user "normalised get_weather {\"city\":\"Paris\"}"]
        (_, called) <- ask fixture (withTools (conversation asked))
        use <- pure (toolUse called)
        use ! "input" @?= Aeson.object ["city" .= ("Paris" :: Text)]
        (status, answered) <- ask fixture (withTools (conversation (asked <> [saidBack called, toolResult use "sunny"])))
        status @?= 200
        replyText answered @?= "got: sunny"
        launches fixture >>= (@?= 1) . length
    ]

limitTests :: [Tasty.TestTree]
limitTests =
    [ HUnit.testCase "the request's max_tokens is the CLI's output limit, and a response that hits it ends there with that stop reason, and the session goes on from it" $ withFixture id \fixture -> do
        (status, cut) <- ask fixture (conversation [user "maxtokens"])
        status @?= 200
        cut ! "stop_reason" @?= "max_tokens"
        replyText cut @?= "cut off mid-sen"
        logLines fixture >>= (HUnit.assertBool "the output limit is the request's" . elem "ENV CLAUDE_CODE_MAX_OUTPUT_TOKENS=1024")
        (_, next) <- ask fixture (conversation [user "maxtokens", saidBack cut, user "echo go"])
        replyText next @?= "go"
        launches fixture >>= (@?= 1) . length
    , HUnit.testCase "a streamed response that hits max_tokens ends at its message_stop" $ withFixture id \fixture -> do
        (status, events) <- askStreaming fixture (conversation [user "maxtokens"])
        status @?= 200
        map fst events @?= ["message_start", "content_block_start", "content_block_delta", "content_block_delta", "content_block_delta", "content_block_delta", "content_block_delta", "content_block_stop", "message_delta", "message_stop"]
        snd (events !! 8) ! "delta" ! "stop_reason" @?= "max_tokens"
        Text.concat [text | (_, event) <- events, Aeson.String text <- [event ! "delta" ! "text"]] @?= "cut off mid-sen"
    , HUnit.testCase "a request that changes max_tokens runs in a process of its own limit" $ withFixture id \fixture -> do
        let limited = \case
                Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "max_tokens" (Aeson.Number 77) object)
                other -> other
        _ <- ask fixture (conversation [user "echo one"])
        (_, answered) <- ask fixture (limited (conversation [user "echo one", assistant "one", user "echo two"]))
        replyText answered @?= "two"
        logged <- logLines fixture
        filter ("ENV CLAUDE_CODE_MAX_OUTPUT_TOKENS=" `List.isPrefixOf`) logged @?= ["ENV CLAUDE_CODE_MAX_OUTPUT_TOKENS=1024", "ENV CLAUDE_CODE_MAX_OUTPUT_TOKENS=77"]
    , HUnit.testCase "the CLI's retries of its request are reported" $ withFixture id \fixture -> do
        (status, answered) <- ask fixture (conversation [user "retry"])
        status @?= 200
        replyText answered @?= "retried"
        logged <- logLines fixture
        HUnit.assertBool (show logged) ("REPORT Claude Code retries its request, attempt 2 of 10 in 1000 ms, after status 529 server_error" `elem` logged)
    ]

rejectionTests :: [Tasty.TestTree]
rejectionTests =
    [ HUnit.testCase "a message that Claude Code makes up for a failed request is that failure as the API gives it, and no other session is tried" $ Monad.forM_ rejections \(line, expectedStatus, expectedKind, expectedMessage) -> withFixture id \fixture -> do
        (status, body) <- ask fixture (conversation [user ("synthetic " <> line)])
        status @?= expectedStatus
        body ! "type" @?= "error"
        body ! "error" ! "type" @?= Aeson.String expectedKind
        body ! "error" ! "message" @?= Aeson.String expectedMessage
        launches fixture >>= (@?= 1) . length
    , HUnit.testCase "a streamed request that Claude Code can't make is refused before any event, as the API does" $ withFixture id \fixture -> do
        (status, events) <- askStreaming fixture (conversation [user "synthetic invalid_request Prompt is too long"])
        status @?= 400
        events @?= []
    ]
  where
    rejections =
        [ ("invalid_request Prompt is too long", 400, "invalid_request_error", "Prompt is too long")
        , ("rate_limit API Error: 429 {\"type\":\"error\",\"error\":{\"type\":\"rate_limit_error\",\"message\":\"slow down\"}}", 429, "rate_limit_error", "slow down")
        , ("none API Error: 529 Overloaded", 529, "overloaded_error", "API Error: 529 Overloaded")
        , ("authentication_failed Invalid API key · Please run /login", 401, "authentication_error", "Invalid API key · Please run /login")
        , ("unknown something odd happened", 502, "api_error", "something odd happened")
        ]

usage :: Int -> Aeson.Value
usage input = Aeson.object ["input_tokens" .= input, "cache_read_input_tokens" .= (30 :: Int), "cache_creation_input_tokens" .= (0 :: Int), "output_tokens" .= (7 :: Int)]

geminiTests :: [Tasty.TestTree]
geminiTests =
    [ HUnit.testCase "a message is answered with the model's text, its stop reason and its usage, and the model and effort are the CLI's slug" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (withEffort "low" (geminiConversation [user "echo hello"]))
        status @?= 200
        replyText message @?= "hello"
        message ! "role" @?= "assistant"
        message ! "model" @?= "gemini-test"
        message ! "stop_reason" @?= "end_turn"
        message ! "usage" @?= usage 10
        logged <- logLines fixture
        HUnit.assertBool (show logged) ("MODEL gemini-test-low" `elem` logged)
        [started] <- launches fixture
        started @?= "acp --disable-telemetry"
    , HUnit.testCase "a message whose tokens the CLI doesn't record has a usage without counts, not one of 0" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (geminiConversation [user "uncounted hello"])
        status @?= 200
        replyText message @?= "hello"
        message ! "usage" @?= Aeson.object []
        (_, events) <- askStreaming fixture (geminiConversation [user "uncounted hello"])
        [snd event ! "usage" | event <- events, fst event == "message_delta"] @?= [Aeson.object []]
    , HUnit.testCase "a streamed message has a thinking block for the thought and a text block for the words, each streamed as it comes" $ withFixture id \fixture -> do
        (status, events) <- askStreaming fixture (geminiConversation [user "think hello"])
        status @?= 200
        map fst events @?= ["message_start", "content_block_start", "content_block_delta", "content_block_stop", "content_block_start", "content_block_delta", "content_block_delta", "content_block_stop", "message_delta", "message_stop"]
        snd (events !! 1) ! "content_block" ! "type" @?= "thinking"
        snd (events !! 2) ! "delta" ! "thinking" @?= "hm"
        snd (events !! 4) ! "index" @?= Aeson.Number 1
        Text.concat [text | (_, event) <- events, Aeson.String text <- [event ! "delta" ! "text"]] @?= "hello"
        snd (events !! 8) ! "delta" ! "stop_reason" @?= "end_turn"
    , HUnit.testCase "a refusal is the model's stop reason, not an error" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (geminiConversation [user "refuse"])
        status @?= 200
        message ! "stop_reason" @?= "refusal"
    , HUnit.testCase "a request with the API's wait tool is refused for a Gemini model, to which agy brings no second result of a call" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (withWait (withTools (geminiConversation [user "hello"])))
        (status, message ! "error" ! "message") @?= (400, "gemini-test does not support async tools")
    , HUnit.testCase "the system prompt is the agent's in full, a 400 KB one too" $ withFixture id \fixture -> do
        let big = case geminiConversation [user "echo hi"] of
                Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "system" (Aeson.String (Text.replicate 400000 "x")) object)
                other -> other
        (status, message) <- ask fixture big
        status @?= 200
        replyText message @?= "hi"
        [loaded] <- filter ("LOAD " `List.isPrefixOf`) <$> logLines fixture
        HUnit.assertBool loaded (read (Text.unpack (Text.drop 7 (snd (Text.breakOn "record=" (Text.pack loaded))))) >= (400000 :: Int))
    , HUnit.testCase "a request that extends the conversation sends only the new message into the session that is at it" $ withFixture id \fixture -> do
        (_, first) <- ask fixture (geminiConversation [user "echo one"])
        replyText first @?= "one"
        (_, second) <- ask fixture (geminiConversation [user "echo one", assistant "one", user "echo two"])
        replyText second @?= "two"
        (_, third) <- ask fixture (geminiConversation [user "echo one", assistant "one", user "echo two", assistant "two", user "count"])
        replyText third @?= "steps=0 prompts=3"
        launches fixture >>= (@?= 1) . length
    , HUnit.testCase "a conversation that no session is at starts one that has its history as the conversation it resumes, with the system prompt in the agent's record" $ withFixture id \fixture -> do
        (_, message) <- ask fixture (geminiConversation [user "x", assistant "y", user "count"])
        replyText message @?= "steps=2 prompts=1"
        logged <- logLines fixture
        HUnit.assertBool (show logged) (any (\line -> "LOAD " `List.isPrefixOf` line && "steps=2 record=" `List.isInfixOf` line) logged)
        launches fixture >>= (@?= 1) . length
    , HUnit.testCase "a CLI of another version, whose conversations relayer can't write, is refused, as it would give the model its own system prompt" $ withFixture id \fixture -> do
        writeFile (fixture.logFile <> ".version") "0.0.1\n"
        (status, _) <- ask fixture (geminiConversation [user "x", assistant "y", user "count"])
        status @?= 502
        launches fixture >>= (@?= 0) . length
    , HUnit.testCase "the CLI's version is asked once, not at each session it starts" $ withFixture id \fixture -> do
        _ <- ask fixture (geminiConversation [user "echo one"])
        _ <- ask fixture (geminiConversation [user "echo two"])
        launches fixture >>= (@?= 2) . length
        length . filter (== "ARGS --version") <$> logLines fixture >>= (@?= 1)
    , HUnit.testCase "a session whose process was stopped when idle resumes its conversation" $ withFixture (\c -> c{idleGrace = 0.05}) \fixture -> do
        _ <- ask fixture (geminiConversation [user "echo one"])
        waitUntil (any ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture)
        (_, message) <- ask fixture (geminiConversation [user "echo one", assistant "one", user "count"])
        replyText message @?= "steps=0 prompts=1"
        launches fixture >>= (@?= 2) . length
    , HUnit.testCase "an idle session is discarded before a prompt cache would expire, its conversation with it, and the conversation starts again from its history" $ withFixture (\c -> c{idleGrace = 0.05, cacheLifetime = 0.2}) \fixture -> do
        _ <- ask fixture (geminiConversation [user "echo one"])
        waitUntil (null <$> Directory.listDirectory (fixture.configuration.stateDirectory </> "agy" </> "sessions"))
        (_, message) <- ask fixture (geminiConversation [user "echo one", assistant "one", user "count"])
        replyText message @?= "steps=2 prompts=1"
    , HUnit.testCase "a request that changes the effort sets the model again in the same process" $ withFixture id \fixture -> do
        _ <- ask fixture (withEffort "low" (geminiConversation [user "echo one"]))
        (_, message) <- ask fixture (withEffort "xhigh" (geminiConversation [user "echo one", assistant "one", user "count"]))
        replyText message @?= "steps=0 prompts=2"
        launches fixture >>= (@?= 1) . length
        logged <- logLines fixture
        filter ("MODEL " `List.isPrefixOf`) logged @?= ["MODEL gemini-test-low", "MODEL gemini-test-xhigh"]
    , HUnit.testCase "without an effort, thinking that is disabled is the lowest level and a budget is the level it fits, and an effort is the level whatever the thinking" $ withFixture id \fixture -> do
        let thinking value request = case request of
                Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "thinking" value object)
                other -> other
            enabled budget = Aeson.object ["type" .= ("enabled" :: Text), "budget_tokens" .= (budget :: Int)]
        mapM_
            (\(index, change) -> ask fixture (change (geminiConversation [user ("echo " <> Text.pack (show (index :: Int)))])))
            (zip [1 ..] [thinking (Aeson.object ["type" .= ("disabled" :: Text)]), thinking (enabled 2048), thinking (enabled 2049), thinking (enabled 16384), thinking (enabled 16385), withEffort "high" . thinking (Aeson.object ["type" .= ("disabled" :: Text)]), thinking (Aeson.object ["type" .= ("adaptive" :: Text)])])
        logged <- logLines fixture
        filter ("MODEL " `List.isPrefixOf`) logged @?= map ("MODEL gemini-test-" <>) ["low", "low", "medium", "medium", "high", "high", "medium"]
    , HUnit.testCase "an image the model takes is a block of the prompt, and one it doesn't is left out with a note" $ withFixture id \fixture -> do
        let image mimeType = Aeson.object ["type" .= ("image" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= (mimeType :: Text), "data" .= ("AAAA" :: Text)]]
            message = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("text" :: Text), "text" .= ("echo look" :: Text)], image "image/png", image "image/bmp"]]
        (status, answered) <- ask fixture (geminiConversation [message])
        status @?= 200
        HUnit.assertBool (show answered) ("[an image that the model can't be shown was left out]" `Text.isInfixOf` replyText answered)
        logged <- logLines fixture
        HUnit.assertBool (show logged) ("IMAGES 1" `elem` logged)
    , HUnit.testCase "a session whose process has died is replaced by one seeded with the conversation" $ withFixture id \fixture -> do
        _ <- ask fixture (geminiConversation [user "echo one"])
        (status, message) <- ask fixture (geminiConversation [user "echo one", assistant "one", user "die"])
        status @?= 200
        replyText message @?= "alive"
        launches fixture >>= (@?= 2) . length
    , HUnit.testCase "a client that goes away ends the session and removes its conversation and directory" $ withFixture id \fixture -> do
        withManager \manager -> do
            request <- HTTP.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/messages")
            let body = case geminiConversation [user "drift"] of
                    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "stream" (Aeson.Bool True) object)
                    other -> other
            HTTP.withResponse request{HTTP.method = "POST", HTTP.requestHeaders = [("x-api-key", "test-key")], HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode body)} manager \response ->
                Monad.void (HTTP.brRead (HTTP.responseBody response))
        waitUntil (any ("TERMINATED " `List.isPrefixOf`) <$> logLines fixture)
        let sessions = fixture.configuration.stateDirectory </> "agy" </> "sessions"
        waitUntil (null <$> Directory.listDirectory sessions)
    , HUnit.testCase "a tool call ends the response, and the next request's result goes to the session that waits for it" $ withFixture id \fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
        (status, called) <- ask fixture (withTools (geminiConversation asked))
        status @?= 200
        called ! "stop_reason" @?= "tool_use"
        let use = toolUse called
        use ! "name" @?= "get_weather"
        use ! "input" @?= Aeson.object ["city" .= ("Paris" :: Text)]
        (status', answered) <- ask fixture (withTools (geminiConversation (asked <> [saidBack called, toolResult use "sunny"])))
        status' @?= 200
        replyText answered @?= "got: sunny"
        answered ! "stop_reason" @?= "end_turn"
        launches fixture >>= (@?= 1) . length
        logLines fixture >>= (HUnit.assertBool "the shim lists the request's tools" . elem "TOOLS get_weather")
    , HUnit.testCase "a streamed tool call is a tool_use block with the tool's name as the client declared it and the model's arguments, and ends at its stop" $ withFixture id \fixture -> do
        (_, events) <- askStreaming fixture (withTools (geminiConversation [user "tool get_weather {\"city\":\"Paris\"}"]))
        map fst events @?= ["message_start", "content_block_start", "content_block_delta", "content_block_stop", "message_delta", "message_stop"]
        snd (events !! 1) ! "content_block" ! "name" @?= "get_weather"
        snd (events !! 2) ! "delta" ! "partial_json" @?= "{\"city\":\"Paris\"}"
        snd (events !! 4) ! "delta" ! "stop_reason" @?= "tool_use"
        snd (events !! 0) ! "message" ! "usage" @?= Aeson.object []
        snd (events !! 4) ! "usage" @?= usage 1000
    , HUnit.testCase "the calls of one step are one response, though the CLI runs them one after another, and their results are the next request" $ withFixture id \fixture -> do
        let asked = [user "tool get_weather {\"city\":\"Paris\"} | get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"}"]
        (_, called) <- ask fixture (withTools (geminiConversation asked))
        called ! "stop_reason" @?= "tool_use"
        map (! "input") (toolUses called) @?= [Aeson.object ["city" .= (city :: Text)] | city <- ["Paris", "Rome", "Oslo"]]
        (_, answered) <- ask fixture (withTools (geminiConversation (asked <> [saidBack called, toolResults (zip (toolUses called) ["sunny", "rain", "snow"])])))
        replyText answered @?= "got: sunny,rain,snow"
        answered ! "stop_reason" @?= "end_turn"
        launches fixture >>= (@?= 1) . length
    , HUnit.testCase "a conversation that ends in tool results that no session waits for is seeded whole, and the model is sent a prompt to go on" $ withFixture id \fixture -> do
        let called = Aeson.object ["role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_1" :: Text), "name" .= ("get_weather" :: Text), "input" .= Aeson.object ["city" .= ("Paris" :: Text)]]]]
            result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_1" :: Text), "content" .= ("sunny" :: Text)]]]
        (status, answered) <- ask fixture (withTools (geminiConversation [user "weather?", called, result]))
        status @?= 200
        replyText answered @?= "heard: Continue from where you left off."
        logged <- logLines fixture
        HUnit.assertBool (show logged) (any (\line -> "LOAD " `List.isPrefixOf` line && "steps=3 " `List.isInfixOf` line) logged)
    , HUnit.testCase "a call that the CLI fails itself is not the client's, and the turn goes on" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (withTools (geminiConversation [user "bad"]))
        status @?= 200
        replyText message @?= "recovered"
        message ! "stop_reason" @?= "end_turn"
    , HUnit.testCase "a tool that the agent doesn't have fails the turn" $ withFixture id \fixture -> do
        (status, body) <- ask fixture (geminiConversation [user "unknown"])
        status @?= 502
        HUnit.assertBool (show body) ("run_command" `Text.isInfixOf` (case body ! "error" ! "message" of Aeson.String text -> text; _ -> ""))
    , HUnit.testCase "a turn that fails before the model says anything is a 502 with the CLI's reason" $ withFixture id \fixture -> do
        (status, body) <- ask fixture (geminiConversation [user "fail"])
        status @?= 502
        body ! "error" ! "type" @?= "api_error"
        HUnit.assertBool (show body) ("Not logged in" `Text.isInfixOf` (case body ! "error" ! "message" of Aeson.String text -> text; _ -> ""))
    , HUnit.testCase "a turn that fails is a line of the journal, streamed or not, with the CLI's reason and none of the client's words" $ withFixture id \fixture -> do
        _ <- ask fixture (geminiConversation [user "fail zebra"])
        _ <- askStreaming fixture (geminiConversation [user "fail zebra"])
        journal <- filter ("REPORT gemini-test on agy: " `List.isPrefixOf`) <$> logLines fixture
        length journal @?= 2
        HUnit.assertBool (show journal) (all (\line -> " with 502: Not logged in" `List.isInfixOf` line && not ("zebra" `List.isInfixOf` line)) journal)
    , HUnit.testCase "a model that the CLI doesn't know while it has no list of models is asked for again" $ withFixture id \fixture -> do
        (status, message) <- ask fixture (withModel "gemini-late" (geminiConversation [user "echo hi"]))
        status @?= 200
        replyText message @?= "hi"
        length . filter ("MODEL " `List.isPrefixOf`) <$> logLines fixture >>= (@?= 2)
    , HUnit.testCase "requests for different conversations at once each get their own session" $ withFixture id \fixture -> do
        replies <- Async.mapConcurrently (\name -> ask fixture (geminiConversation [user ("echo " <> name)])) ["a", "b", "c"]
        map (replyText . snd) replies @?= ["a", "b", "c"]
        launches fixture >>= (@?= 3) . length
    ]

failureTests :: [Tasty.TestTree]
failureTests =
    [ HUnit.testCase "a request needs the key, in x-api-key or as a bearer token" $ withFixture id \fixture -> do
        (none, _) <- post fixture [] (conversation [user "echo hi"])
        none @?= 401
        (wrong, body) <- post fixture [("x-api-key", "other")] (conversation [user "echo hi"])
        wrong @?= 401
        fmap (\parsed -> parsed ! "error" ! "type") (Aeson.decode body) @?= Just "authentication_error"
        (bearer, _) <- post fixture [("authorization", "Bearer test-key")] (conversation [user "echo hi"])
        bearer @?= 200
    , HUnit.testCase "a request that isn't one is answered 400, and another endpoint 404" $ withFixture id \fixture -> do
        let rejected body = do
                (status, response) <- post fixture [("x-api-key", "test-key")] body
                status @?= 400
                fmap (\parsed -> parsed ! "error" ! "type") (Aeson.decode response) @?= Just "invalid_request_error"
        rejected (conversation [])
        rejected (conversation [assistant "hi"])
        rejected (Aeson.object ["model" .= ("m" :: Text)])
        withManager \manager -> do
            request <- HTTP.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/embeddings")
            response <- HTTP.httpLbs request{HTTP.requestHeaders = [("x-api-key", "test-key")], HTTP.checkResponse = \_ _ -> pure ()} manager
            Types.statusCode (HTTP.responseStatus response) @?= 404
    , HUnit.testCase "a turn that fails before the model says anything is a 502 with Claude Code's reason" $ withFixture id \fixture -> do
        (status, body) <- ask fixture (conversation [user "fail"])
        status @?= 502
        body ! "type" @?= "error"
        body ! "error" ! "type" @?= "api_error"
        HUnit.assertBool (show body) ("Not logged in" `Text.isInfixOf` (case body ! "error" ! "message" of Aeson.String text -> text; _ -> ""))
    , HUnit.testCase "requests for different conversations at once each get their own session" $ withFixture id \fixture -> do
        replies <- Async.mapConcurrently (\name -> ask fixture (conversation [user ("echo " <> name)])) ["a", "b", "c"]
        map (replyText . snd) replies @?= ["a", "b", "c"]
        launches fixture >>= (@?= 3) . length
    ]

configurationFileTests :: [Tasty.TestTree]
configurationFileTests =
    [ HUnit.testCase "a key that relayer doesn't know, a key that is missing, or a flag stops it, with what is wrong" $ Temp.withSystemTempDirectory "configuration-test" \directory -> do
        let file = directory </> "relayer.json"
            stops arguments expected = do
                (code, _, errors) <- Process.readProcessWithExitCode "relayer" arguments ""
                HUnit.assertBool errors (code /= Exit.ExitSuccess && expected `List.isInfixOf` errors)
            complete = ["host" .= ("127.0.0.1" :: Text), "port" .= (0 :: Int), "stateDirectory" .= directory, "keyFile" .= (directory </> "key"), "claude" .= ("claude" :: Text), "agy" .= ("agy" :: Text), "idleGrace" .= (60 :: Int), "cacheLifetime" .= (3600 :: Int), "toolTimeout" .= (3600 :: Int), "accounts" .= ([] :: [Aeson.Value])]
        Aeson.encodeFile file (Aeson.object complete)
        stops ["serve", file] "refreshes"
        Aeson.encodeFile file (Aeson.object ("refreshes" .= (0 :: Int) : "refresh" .= (0 :: Int) : complete))
        stops ["serve", file] "refresh"
        stops ["serve", file, "--port", "80"] "--port"
    ]

smokeTests :: [Tasty.TestTree]
smokeTests =
    [ HUnit.testCase "the checks that don't need a model pass against the stand-in: the login, the events of a stream, the keep-warm fork that leaves nothing" $ Temp.withSystemTempDirectory "smoke-test" \directory -> do
        executable <- Environment.getExecutablePath
        claude <- writeScript (directory </> "claude") ("exec " <> show executable <> " --fake-claude " <> show (directory </> "log") <> " \"$@\"\n")
        writeFile (directory </> "token") "not-a-token\n"
        (code, output, errors) <- Process.readProcessWithExitCode "bash" ["scripts/smoke", "--oauth-token-file", directory </> "token", "--claude", claude, "--cache-lifetime", "6", "login", "streaming", "keep-warm"] ""
        let said = output <> errors
        HUnit.assertBool said (code == Exit.ExitSuccess)
        Monad.forM_ ["ok    a wrong key is refused", "ok    message_start has the message and its usage", "ok    the CLI wrote the API's events as stream_event lines", "ok    the fork read the prompt cache", "ok    the fork was stopped before the model answered", "ok    the fork's transcript is gone", "ok    no claude process is left"] \expected ->
            HUnit.assertBool (expected <> " is not in:\n" <> said) (expected `List.isInfixOf` said)
    ]
