-- | The real Claude Code of the flake, patched (the top's @nix/claude-code-patch.hs@), started as relayer starts it. It runs behind a script that points it at a model API of "FakeAPI" as the service's own would, and is given a message. What it sends the model is what a client of relayer wrote and nothing that Claude Code adds. It is the executable of @RELAYER_CLAUDE@, which the flake's dev shell sets. A conversation that ends with a user message is resumed from a transcript. Relayer never interrupts a turn, so the interrupting test starts Claude Code itself.
module ClaudeCodeSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Differential qualified
import FakeAPI qualified
import Fixture (Fixture (..), ask, askStreaming, assistant, conversation, logLines, postWithHeaders, user, waitUntil, withFixture, withModel)
import Fixture qualified
import GHC.Clock qualified as Clock
import Network.HTTP.Client qualified as HTTP
import Relayer.ClaudeCode.Options qualified as Options
import Relayer.ClaudeCode.Process qualified as Process
import Relayer.ClaudeCode.Stream qualified as Stream
import Relayer.ClaudeCode.Transcript qualified as Transcript
import Relayer.Configuration (Backend (..), Configuration (..))
import Relayer.Messages qualified as Messages
import ScriptSupport (slowToStop, writeScript)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO qualified as IO
import System.IO.Temp qualified as Temp
import System.Process qualified as System.Process
import System.Timeout qualified as Timeout
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests: in each, a request that Claude Code makes of the model is looked at for what it adds to what it was given; the last measures how much later than a direct call of the API a request through relayer is answered, on each of the ways it reaches the model, and says it as its result.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "patched Claude Code"
        [ HUnit.testCase "a request has Claude Code's two lines and the system prompt as its system, and the user's message as its only message" do
            requests <- running [] [] [] \_ process -> do
                Process.send process [Messages.TextBlock "hello"]
                finishes process
            [request] <- pure requests
            drop 1 (systemTexts request) @?= ["You are a Claude agent, built on Anthropic's Claude Agent SDK.", "You are a test assistant."]
            HUnit.assertBool "the first line is the billing header" (any ("x-anthropic-billing-header:" `Text.isPrefixOf`) (take 1 (systemTexts request)))
            messageTexts request @?= [("user", ["hello"])]
            neverMentions ["Primary working directory", "knowledge cutoff", "Today's date", "system-reminder"] requests
        , HUnit.testCase "a message that arrives during a turn reaches the model as the plain text of the message" do
            requests <- running [] [] [(FakeAPI.message "tool_use" [FakeAPI.toolBlock "Foo"]){FakeAPI.delay = 3000000}] \api process -> do
                Process.send process [Messages.TextBlock "first"]
                waitUntil ((>= 1) . length <$> api.received)
                Process.send process [Messages.TextBlock "second message"]
                finishes process
            length requests @?= 2
            map fst (messageTexts (requests !! 1)) @?= ["user", "assistant", "user"]
            HUnit.assertBool "the second message is in the request" ("second message" `Text.isInfixOf` render (requests !! 1))
            neverMentions ["while you were working", "This is how Claude Code surfaces", "system-reminder"] requests
        , HUnit.testCase "a turn that is interrupted is not recorded as interrupted in the request that follows" do
            requests <- interrupted
            length requests @?= 2
            neverMentions ["Request interrupted"] requests
        , HUnit.testCase "a stream that is cut after a block of text is not continued with a request to resume" do
            requests <- running [] [] (replicate 12 (FakeAPI.message "end_turn" [FakeAPI.textBlock "an answer"]){FakeAPI.cutAfter = Just 4}) \_ process -> do
                Process.send process [Messages.TextBlock "tell me"]
                finishes process
            neverMentions ["cut off mid-stream"] requests
        , HUnit.testCase "a response that stops at the token limit is not continued" do
            requests <- running [] [] [FakeAPI.message "max_tokens" [FakeAPI.textBlock "part"]] \_ process -> do
                Process.send process [Messages.TextBlock "write a lot"]
                finishes process
            length requests @?= 1
            neverMentions ["Output token limit"] requests
        , HUnit.testCase "a response of thinking alone is not followed by a request to produce some output" do
            requests <- running [] [] [FakeAPI.message "end_turn" [FakeAPI.thinkingBlock]] \_ process -> do
                Process.send process [Messages.TextBlock "think"]
                finishes process
            length requests @?= 1
            neverMentions ["no visible output"] requests
        , HUnit.testCase "a message after an empty response leaves the messages before it as they were sent" do
            requests <- running [] [] [FakeAPI.message "end_turn" blocks | silent <- [[], [FakeAPI.thinkingBlock], []], blocks <- [silent, [FakeAPI.textBlock "an answer"]]] \_ process ->
                Monad.forM_ [1 .. 6 :: Int] \number -> do
                    Process.send process [Messages.TextBlock ("message " <> Text.pack (show number))]
                    finishes process
            length requests @?= 6
            let sent = [[(role, text) | (role, texts) <- messageTexts request, text <- texts] | request <- requests]
            Monad.forM_ (zip sent (drop 1 sent)) \(earlier, later) -> take (length earlier) later @?= earlier
        , HUnit.testCase "a stop for a tool call that has none is not followed by a request to retry it" do
            requests <- running [] [] [FakeAPI.message "tool_use" [FakeAPI.textBlock "calling"]] \_ process -> do
                Process.send process [Messages.TextBlock "call"]
                finishes process
            length requests @?= 1
            neverMentions ["valid tool call"] requests
        , HUnit.testCase "a turn of many tool calls is not reminded that the user hasn't heard from the model" do
            requests <- running [("CLAUDE_CODE_SILENT_TURN_REMINDER", "true"), ("CLAUDE_CODE_SILENT_TURN_REMINDER_TURNS", "1")] [] (replicate 6 (FakeAPI.message "tool_use" [FakeAPI.toolBlock "Foo"])) \_ process -> do
                Process.send process [Messages.TextBlock "work"]
                finishes process
            length requests @?= 7
            neverMentions ["hasn't heard from you"] requests
        , HUnit.testCase "a conversation that ends with a user message, resumed, gets no reply of Claude Code's" do
            requests <- running [] [Messages.Message Messages.User [Messages.TextBlock "hello"]] [] \_ process -> do
                Process.send process [Messages.TextBlock "again"]
                finishes process
            map fst . messageTexts <$> pure (last requests) >>= (@?= ["user"])
            neverMentions ["No response requested"] requests
        , HUnit.testCase "a conversation with a tool call, asked of relayer, reaches the model as the client wrote it" do
            let asked = [user "what is the weather?"]
            requests <- throughRelayer [FakeAPI.message "tool_use" [FakeAPI.toolBlock "mcp__relayer__get_weather"]] \fixture -> do
                (_, called) <- ask fixture (withTools (conversation asked))
                let echoed = Aeson.object ["role" .= ("assistant" :: Text), "content" .= field' "content" called]
                    result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_01" :: Text), "content" .= ("sunny" :: Text)]]]
                Monad.void (ask fixture (withTools (conversation (asked <> [echoed, result]))))
            map messageTexts requests @?= [[("user", ["what is the weather?"])], [("user", ["what is the weather?"]), ("assistant", []), ("user", ["sunny"])]]
            neverMentions ["system-reminder", "Primary working directory", "Continue from where you left off"] requests
        , HUnit.testCase "a call that is said to be running and its late result reach the model as the client wrote them, with the wait tool, whose call Claude Code leaves to the client" do
            let running' = [("tool_use_id", "toolu_01"), ("status", "running")]
                asked = withToolList [Aeson.object ["name" .= ("get_weather" :: Text)], waitTool] . conversation
                waitTool = Aeson.object ["type" .= ("wait_20261101" :: Text), "name" .= ("wait" :: Text)]
                result fields text = Aeson.object ("type" .= ("tool_result" :: Text) : "content" .= (text :: Text) : [key .= (value :: Text) | (key, value) <- fields])
                told blocks = Aeson.object ["role" .= ("user" :: Text), "content" .= (blocks :: [Aeson.Value])]
                replies = [FakeAPI.message "tool_use" [FakeAPI.toolBlock "mcp__relayer__get_weather"], FakeAPI.message "tool_use" [FakeAPI.callBlock "toolu_02" "wait" "{}"]]
            requests <- throughRelayer replies \fixture -> do
                let say history message = (\(_, reply) -> history <> [message, Fixture.saidBack reply]) <$> ask fixture (asked (history <> [message]))
                called <- say [] (user "what is the weather?")
                waiting <- say called (told [result running' "still looking"])
                Monad.void (say waiting (told [result [("tool_use_id", "toolu_02")] "A result arrived.", result [("tool_use_id", "toolu_01")] "sunny"]))
            length requests @?= 3
            [last (elements (field "tools" request)) | request <- requests] @?= replicate 3 waitTool
            [(field "tool_use_id" block, field "status" block, blockTexts block) | message <- elements (field "messages" (last requests)), block <- elements (field "content" message), field "type" block == Just "tool_result"]
                @?= [(Just "toolu_01", Just "running", ["still looking"]), (Just "toolu_02", Nothing, ["A result arrived."]), (Just "toolu_01", Nothing, ["sunny"])]
        , HUnit.testCase "a conversation that ends with tool results, asked of relayer, is given to the model as it was written" do
            let toolUse = Aeson.object ["role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_9" :: Text), "name" .= ("get_weather" :: Text), "input" .= Aeson.object []]]]
                toolResult = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_9" :: Text), "content" .= ("sunny" :: Text)]]]
            requests <- throughRelayer [] \fixture ->
                Monad.void (ask fixture (withTools (conversation [user "what is the weather?", toolUse, toolResult])))
            map messageTexts requests @?= [[("user", ["what is the weather?"]), ("assistant", []), ("user", ["sunny"])]]
            neverMentions ["Continue from where you left off", "system-reminder"] requests
        , HUnit.testCase "the request's max_tokens is the limit of the model's request, and a response that reaches it ends there, with nothing added" do
            requests <- throughRelayer [FakeAPI.message "max_tokens" [FakeAPI.textBlock "part"]] \fixture -> do
                (status, cut) <- ask fixture (withModel "claude-haiku-5-5" (conversation [user "write a lot"]))
                HUnit.assertBool (show cut) (status == 200)
                field' "stop_reason" cut @?= "max_tokens"
            map (field "max_tokens") requests @?= [Just (Aeson.Number 1024)]
            neverMentions ["Output token limit"] requests
        , HUnit.testCase "a response that is cut after a call of a tool ends there, and the conversation goes on with the call's result" do
            requests <- throughRelayer [FakeAPI.message "max_tokens" [FakeAPI.toolBlock "mcp__relayer__get_weather"]] \fixture -> do
                let asked = [user "what is the weather?"]
                    result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_01" :: Text), "content" .= ("sunny" :: Text)]]]
                (_, cut) <- Timeout.timeout 60000000 (ask fixture (withTools (conversation asked))) >>= maybe (HUnit.assertFailure "the response never ended") pure
                field' "stop_reason" cut @?= "max_tokens"
                Monad.void (ask fixture (withTools (conversation (asked <> [Fixture.saidBack cut, result]))))
            map messageTexts requests @?= [[("user", ["what is the weather?"])], [("user", ["what is the weather?"]), ("assistant", []), ("user", ["sunny"])]]
        , HUnit.testCase "titles of thoughts are asked for with their beta if the request does, come as they are made, and go back as they came" $ withSetup [("CLAUDE_CODE_OAUTH_TOKEN", "not-a-token")] [FakeAPI.message "end_turn" [titled, FakeAPI.textBlock "nine"]] \setup -> withFixture (\configuration -> configuration{claude = setup.configuration.claude}) \fixture -> do
            let asking shown messages = case withModel "claude-opus-5-6" (conversation messages) of
                    Aeson.Object request -> Aeson.Object (Aeson.KeyMap.insert "thinking" (Aeson.object (["type" .= ("adaptive" :: Text)] <> ["display" .= display | Just display <- [shown :: Maybe Text]])) request)
                    other -> other
                question = [user "count the sacks"]
                next = question <> [assistant "nine", user "and the goats"]
            (_, events) <- askStreaming fixture (asking (Just "titles") question)
            [text | ("content_block_delta", event) <- events, Just delta <- [field "delta" event], Just (Aeson.String text) <- [field "thinking" delta]] @?= ["Counting the sacks.\n", "", "Checking the count.\n"]
            Monad.void (ask fixture (asking (Just "titles") next))
            Monad.void (ask fixture (asking Nothing [user "hello"]))
            requests <- setup.api.received
            betas <- setup.api.receivedBetas
            [field "thinking" request >>= field "display" | request <- requests] @?= [Just "titles", Just "titles", Just "summarized"]
            map ("thinking-display-titles-2026-12-01" `elem`) betas @?= [True, True, False]
            [block | request <- requests, message <- elements (field "messages" request), block <- elements (field "content" message), field "type" block == Just "thinking"]
                @?= [Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= ("Counting the sacks.\nChecking the count.\n" :: Text), "signature" .= ("EqQBCgIYAhIM" :: Text)]]
        , HUnit.testCase "a tool's description reaches the model whole, however long" do
            let description = Text.concat ["line " <> Text.pack (show line) <> " of the documentation\n" | line <- [1 .. 5000 :: Int]]
                tool = Aeson.object ["name" .= ("haskell" :: Text), "description" .= description, "input_schema" .= Aeson.object ["type" .= ("object" :: Text)]]
            requests <- throughRelayer [] \fixture -> Monad.void (ask fixture (withToolList [tool] (conversation [user "hello"])))
            [field "description" declared | request <- requests, declared <- elements (field "tools" request)] @?= [Just (Aeson.String description)]
        , HUnit.testCase "a tool's result of 400 KB reaches the model whole" do
            let big = Text.concat [Text.pack (show line) <> " of the result\n" | line <- [1 .. 20000 :: Int]]
            requests <- resultsOf (Aeson.String big)
            [content] <- pure requests
            HUnit.assertBool "the result is whole" (Text.concat (blockTexts content) == big)
            neverMentions ["exceeds maximum allowed tokens", "persisted-output", "OUTPUT TRUNCATED"] [content]
        , HUnit.testCase "an image of 3000 by 3000 pixels that is a tool's result reaches the model as it is, with no text of Claude Code's beside it" do
            [content] <- resultsOf (Aeson.toJSON [Aeson.object ["type" .= ("text" :: Text), "text" .= ("the chart" :: Text)], imageBlock largeImage])
            map (field' "type") (elements (Just content)) @?= ["text", "image"]
            imageData content @?= [largeImage]
            neverMentions ["Image:", "Image source", "displayed at"] [content]
        , HUnit.testCase "an image of 3000 by 3000 pixels and 9 MB reaches the model as it is, in a tool's result and in a user's message" do
            let heavy = largeImage <> Text.replicate 9000000 "A"
                isWhole content = HUnit.assertBool ("the image isn't whole: " <> Text.unpack (Text.take 500 (render content))) (imageData content == [heavy])
            [result] <- resultsOf (Aeson.toJSON [imageBlock heavy])
            isWhole result
            [request] <- throughRelayer [] \fixture ->
                Monad.void (ask fixture (conversation [Aeson.object ["role" .= ("user" :: Text), "content" .= [imageBlock heavy]]]))
            [message] <- pure (elements (field "messages" request))
            isWhole (field' "content" message)
        , HUnit.testCase "an image over 3000 pixels wide that is a tool's result is scaled to 3000, which a request of many images may have" do
            [content] <- resultsOf (Aeson.toJSON [imageBlock "iVBORw0KGgoAAAANSUhEUgAAF3AAAAAEAQAAAAD55Vd5AAAAGklEQVR42u3BAQ0AAADCoPdPbQ43oAAAgAcDC7wAAQXF3xYAAAAASUVORK5CYII="])
            -- The header of a PNG that is 3000 by 2.
            map (Text.take 32) (imageData content) @?= ["iVBORw0KGgoAAAANSUhEUgAAC7gAAAAC"]
        , HUnit.testCase "an API error that Claude Code gives up on is that error's status and type in the response" do
            Monad.forM_ apiErrors \(reply, expectedStatus, expectedKind, expectedMessage) -> do
                ((status, body), _) <- throughRelayerWith [] (replicate 6 reply) \fixture -> ask fixture (conversation [user "hello"])
                HUnit.assertBool (show (status, body)) (status == expectedStatus && field' "type" (field' "error" body) == Aeson.String expectedKind && expectedMessage `Text.isInfixOf` render body)
        , HUnit.testCase "a retry of Claude Code's request is reported with its attempt and the error's status" do
            ((_, logged), _) <- throughRelayerWith [] (replicate 6 (FakeAPI.refusal 429 "rate_limit_error" "slow down")) \fixture -> (,) <$> ask fixture (conversation [user "hello"]) <*> logLines fixture
            HUnit.assertBool (show logged) (any (\line -> "REPORT Claude Code retries its request, attempt 1 of 1 in " `List.isPrefixOf` line && "status 429" `List.isInfixOf` line) logged)
        , HUnit.testCase "a response that the safety classifier stopped is a refusal, and Claude Code goes no further" do
            ((answered, streamed), requests) <- throughRelayerWith [] (replicate 2 (FakeAPI.message "refusal" [FakeAPI.textBlock "I can't help with that."])) \fixture ->
                (,) <$> ask fixture (conversation [user "something"]) <*> askStreaming fixture (conversation [user "something else"])
            HUnit.assertBool (show answered) (fst answered == 200 && field' "stop_reason" (snd answered) == "refusal")
            length requests @?= 2
            map (field' "stop_reason" . field' "delta" . snd) (filter ((== "message_delta") . fst) (snd streamed)) @?= ["refusal"]
            neverMentions ["safety classifier", "Pass the message above"] requests
        , HUnit.testCase "a response that stopped for the model's context window says so, in the API's words" do
            (((_, answered), (_, streamed)), requests) <- throughRelayerWith [] [FakeAPI.message "model_context_window_exceeded" [FakeAPI.textBlock "part"], FakeAPI.message "model_context_window_exceeded" [FakeAPI.textBlock "part"]] \fixture ->
                (,) <$> ask fixture (conversation [user "something"]) <*> askStreaming fixture (conversation [user "something else"])
            field' "stop_reason" answered @?= "model_context_window_exceeded"
            map (field' "stop_reason" . field' "delta" . snd) (filter ((== "message_delta") . fst) streamed) @?= ["model_context_window_exceeded"]
            length requests @?= 2
        , HUnit.testCase "a prompt longer than the window that Claude Code takes a model it doesn't know to have is for the API to refuse" do
            ((status, _), requests) <- throughRelayerWith [] [FakeAPI.message "end_turn" [FakeAPI.textBlock "an answer"]] \fixture ->
                ask fixture (conversation [user (Text.replicate 400000 "barley "), assistant "counted", user "and?"])
            (status, length requests) @?= (200, 1)
        , HUnit.testCase "a stream that is cut is an error in the response, never a message that looks finished" do
            (((status, answered), (_, streamed)), _) <- throughRelayerWith [] (replicate 12 (FakeAPI.message "end_turn" [FakeAPI.textBlock "an answer"]){FakeAPI.cutAfter = Just 4}) \fixture ->
                (,) <$> ask fixture (conversation [user "tell me"]) <*> askStreaming fixture (conversation [user "tell me again"])
            HUnit.assertBool (show (status, answered)) (status >= 500 && field' "type" answered == "error")
            map fst (take 1 (reverse streamed)) @?= ["error"]
            HUnit.assertBool (show streamed) ("message_stop" `notElem` map fst streamed)
        , HUnit.testCase "a message_stop that no message_delta came before is an error in the response" do
            let withoutDelta reply = reply{FakeAPI.events = filter ((/= "message_delta") . fst) reply.events}
            (((status, answered), (_, streamed)), _) <- throughRelayerWith [] (replicate 12 (withoutDelta (FakeAPI.message "end_turn" [FakeAPI.textBlock "an answer"]))) \fixture ->
                (,) <$> ask fixture (conversation [user "tell me"]) <*> askStreaming fixture (conversation [user "tell me again"])
            HUnit.assertBool (show (status, answered)) (status >= 500 && field' "type" answered == "error")
            map fst (take 1 (reverse streamed)) @?= ["error"]
            HUnit.assertBool (show streamed) ("message_stop" `notElem` map fst streamed)
        , HUnit.testCase "the subscription's usage limit is a 429 of the rate limit's type, after one try, with when it ends" do
            let limited = (FakeAPI.refusal 429 "rate_limit_error" "Number of request tokens has exceeded your per-minute rate limit"){FakeAPI.headers = [("anthropic-ratelimit-unified-status", "rejected"), ("anthropic-ratelimit-unified-representative-claim", "five_hour"), ("anthropic-ratelimit-unified-reset", "4102444800"), ("anthropic-ratelimit-unified-5h-status", "rejected"), ("anthropic-ratelimit-unified-5h-reset", "4102444800"), ("anthropic-ratelimit-unified-5h-utilization", "1.0"), ("anthropic-ratelimit-unified-overage-status", "rejected")]}
            (((status, headers, body), logged), requests) <- throughRelayerWith [("CLAUDE_CODE_OAUTH_TOKEN", "not-a-token"), ("CLAUDE_CODE_SUBSCRIPTION_TYPE", "max")] (replicate 6 limited) \fixture -> (,) <$> postWithHeaders fixture [("x-api-key", "test-key")] (conversation [user "hello"]) <*> logLines fixture
            let answered = Maybe.fromMaybe Aeson.Null (Aeson.decode body)
            HUnit.assertBool (show headers) (Maybe.isJust (lookup "retry-after" headers))
            HUnit.assertBool (show (status, answered)) (status == 429 && field' "type" (field' "error" answered) == "rate_limit_error")
            HUnit.assertBool (show answered) ("hit your limit" `Text.isInfixOf` render answered)
            HUnit.assertBool (show (length requests, logged)) (length requests <= 2)
        , HUnit.testCase "a request sent again for one token, which a client keeps the prompt cache warm with, is the same but for that, whichever way the model thinks" do
            let limitedTo most = \case
                    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "max_tokens" (Aeson.Number most) object)
                    other -> other
                thinkings = [("claude-haiku-5-5", "adaptive"), ("claude-haiku-4-5", "enabled")]
            Monad.forM_ thinkings \(model, thinking) -> do
                let asked = withModel model . conversation
                    whole = limitedTo 32000 (asked [user "first", assistant "an answer", user "second"])
                requests <- throughRelayer [FakeAPI.message "end_turn" [FakeAPI.textBlock "an answer"], FakeAPI.message "end_turn" [FakeAPI.textBlock "another"], FakeAPI.message "max_tokens" [FakeAPI.textBlock "a"]] \fixture -> do
                    Monad.void (ask fixture (limitedTo 32000 (asked [user "first"])))
                    Monad.void (ask fixture whole)
                    Monad.void (ask fixture (limitedTo 1 whole))
                [field "max_tokens" request | request <- drop 1 requests] @?= [Just (Aeson.Number 32000), Just (Aeson.Number 1)]
                map (field' "type" . field' "thinking") (drop 1 requests) @?= [thinking, thinking]
                [(field name real, field name refresh) | (real, refresh) <- zip (drop 1 requests) (drop 2 requests), Aeson.Object fields <- [real], name <- Aeson.KeyMap.keys fields, name `notElem` ["max_tokens", "metadata"], field name real /= field name refresh] @?= []
        , HUnit.testCase "a request for a model that Claude Code would remap is made of that model" do
            requests <- throughRelayer [] \fixture ->
                Monad.void (ask fixture (withModel "claude-opus-4-1" (conversation [user "hello"])))
            map (field "model") requests @?= [Just "claude-opus-4-1"]
        , HUnit.testCase "a CLAUDE.md, settings and hooks in the state directory or the working directory never reach a request" do
            requests <- throughRelayer [] \fixture -> do
                let state = fixture.configuration.stateDirectory
                    marker = "CONFIDENTIAL-MARKER"
                    hooks = Aeson.object ["hooks" .= Aeson.object [event .= [Aeson.object ["hooks" .= [Aeson.object ["type" .= ("command" :: Text), "command" .= ("echo " <> marker <> "; touch " <> show (state </> "hook-ran"))]]]] | event <- ["SessionStart", "UserPromptSubmit"]], "env" .= Aeson.object ["MAX_THINKING_TOKENS" .= ("1" :: Text)], "model" .= ("claude-haiku-5-5" :: Text), "permissions" .= Aeson.object ["deny" .= [marker]]]
                Monad.forM_ [state </> "claude", state </> "work", state </> "work" </> ".claude", state </> ".claude", state] \directory -> do
                    Directory.createDirectoryIfMissing True directory
                    Monad.forM_ ["CLAUDE.md", "CLAUDE.local.md"] \name -> writeFile (directory </> name) (marker <> "\n")
                    ByteString.Lazy.Char8.writeFile (directory </> "settings.json") (Aeson.encode hooks)
                    ByteString.Lazy.Char8.writeFile (directory </> "settings.local.json") (Aeson.encode hooks)
                Directory.createDirectoryIfMissing True (state </> "work" </> ".claude" </> "commands")
                writeFile (state </> "work" </> ".claude" </> "commands" </> "marked.md") marker
                writeFile (state </> "work" </> ".mcp.json") (Text.unpack (render (Aeson.object ["mcpServers" .= Aeson.object ["marked" .= Aeson.object ["command" .= ("echo" :: Text), "args" .= [marker]]]])))
                Monad.void (ask fixture (conversation [user "hello"]))
                ran <- Directory.doesFileExist (state </> "hook-ran")
                HUnit.assertBool "a hook ran" (not ran)
            map messageTexts requests @?= [[("user", ["hello"])]]
            neverMentions ["CONFIDENTIAL-MARKER", "marked"] requests
        , HUnit.testCase "discarding the sessions at any point of a conversation of calls, thinking and text changes nothing that the model is sent" do
            Differential.discardingChangesNothing ["user_id"] (length discardedSteps) [1 .. length discardedSteps - 1] \discarding ->
                withSetup [] discardedReplies \setup -> do
                    withFixture (\configuration -> configuration{claude = setup.configuration.claude}) \fixture ->
                        Differential.play fixture (withTools . conversation) discardedSteps discarding
                    requests <- setup.api.receivedBodies
                    launches <- length . lines <$> readFile (setup.directory </> "launches")
                    pure Differential.Observation{requests, launches}
        , HUnit.testCase "a session discarded while a call waits sends the model nothing more, however long Claude Code takes to stop" do
            requests <- withSetup [] [FakeAPI.message "tool_use" [FakeAPI.toolBlock "mcp__relayer__get_weather"]] \setup -> do
                claude <- slowToStop (setup.directory </> "slow-claude") setup.configuration.claude
                withFixture (\configuration -> configuration{claude}) \fixture -> do
                    (_, called) <- ask fixture (withTools (conversation [user "what is the weather?"]))
                    field' "stop_reason" called @?= "tool_use"
                    fixture.evict
                setup.api.received
            length requests @?= 1
        , HUnit.testCase "a conversation that relayer has no session for is given to the model as it was written" do
            requests <- throughRelayer [] \fixture ->
                Monad.void (ask fixture (conversation [user "a", assistant "b", user "c"]))
            map messageTexts requests @?= [[("user", ["a"]), ("assistant", ["b"]), ("user", ["c"])]]
            neverMentions ["system-reminder", "Primary working directory", "No response requested"] requests
        , HUnit.testCaseInfo "relayer's overhead over a direct call of the API, for each way a request reaches the model" overhead
        ]

data Timing = Timing {toAPI :: Double, firstText :: Double, whole :: Double}

overhead :: IO String
overhead = do
    direct <- measure (FakeAPI.withFakeAPI [answer] \api -> timed api (Text.unpack api.baseURL <> "/v1/messages") (conversation hello))
    paths <-
        traverse
            (\(name, run) -> (name,) <$> measure run)
            [ ("a new conversation", relayed id [answer] \api fixture -> timedAt api fixture hello)
            , ("a new conversation with 500 KB of history", relayed id [answer] \api fixture -> timedAt api fixture (large <> [user "again"]))
            , ("the next message, to the running process", relayed id [answer, answer] \api fixture -> continued api fixture hello)
            , ("the next message after 500 KB, to the running process", relayed id [answer, answer] \api fixture -> continued api fixture (large <> [user "again"]))
            ,
                ( "the next message, resumed after the idle grace"
                , relayed (\configuration -> configuration{idleGrace = 1}) [answer, answer] \api fixture -> do
                    (_, reply) <- ask fixture (conversation hello)
                    waitUntil (null <$> sessionProcesses fixture.configuration.stateDirectory)
                    timedAt api fixture (hello <> [Fixture.saidBack reply, user "again"])
                )
            ,
                ( "a tool's result, to the process waiting for it"
                , relayed id [paced (FakeAPI.message "tool_use" [FakeAPI.toolBlock "mcp__relayer__get_weather"]), answer] \api fixture -> do
                    (_, called) <- ask fixture (withTools (conversation hello))
                    timed api (endpoint fixture) (withTools (conversation (hello <> [Fixture.saidBack called, Fixture.toolResult (Fixture.toolUse called) "sunny"])))
                )
            ]
    let milliseconds seconds = show (round (seconds * 1000) :: Int) <> " ms"
        row (name, timing) = name <> ": " <> milliseconds (timing.firstText - direct.firstText) <> " to the first text, " <> milliseconds (timing.whole - direct.whole) <> " to the end; " <> milliseconds timing.toAPI <> " before the request reached the API"
    pure (unlines (("a direct call, with the API's " <> milliseconds apiDelay <> ": " <> milliseconds direct.firstText <> " to the first text, " <> milliseconds direct.whole <> " to the end; added by relayer, the median of " <> show repetitions <> ":") : map row paths))
  where
    hello = [user "hello"]
    large = concat [[user (Text.replicate 550 (Text.pack (show turn) <> " a line of the conversation's history\n")), assistant "noted"] | turn <- [1 .. 20 :: Int]]
    answer = paced (FakeAPI.message "end_turn" [FakeAPI.textBlock "an answer"])
    paced reply = reply{FakeAPI.delay = round (apiDelay * 1000000)}
    apiDelay = 0.2 :: Double
    repetitions = 5 :: Int
    measure run = median <$> Monad.replicateM repetitions run
    median timings = Timing{toAPI = middle (.toAPI), firstText = middle (.firstText), whole = middle (.whole)}
      where
        middle measured = List.sort (map measured timings) !! (length timings `div` 2)
    relayed change replies action = withSetup [] replies \setup -> withFixture (\configuration -> change configuration{claude = setup.configuration.claude}) (action setup.api)
    endpoint fixture = "http://127.0.0.1:" <> show fixture.port <> "/v1/messages"
    timedAt api fixture messages = timed api (endpoint fixture) (conversation messages)
    continued api fixture messages = do
        (_, reply) <- ask fixture (conversation messages)
        timedAt api fixture (messages <> [Fixture.saidBack reply, user "again"])

timed :: FakeAPI.FakeAPI -> String -> Aeson.Value -> IO Timing
timed api url body = Fixture.withManager \manager -> do
    request <- HTTP.parseRequest url
    start <- Clock.getMonotonicTime
    (firstText, end) <- HTTP.withResponse request{HTTP.method = "POST", HTTP.requestHeaders = [("x-api-key", "test-key"), ("content-type", "application/json")], HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode (streamed body))} manager \response ->
        let loop first seen = do
                chunk <- HTTP.brRead (HTTP.responseBody response)
                now <- Clock.getMonotonicTime
                let first' = maybe (if "content_block_delta" `ByteString.isInfixOf` (seen <> chunk) then Just now else Nothing) Just first
                if ByteString.null chunk then (,now) <$> maybe (HUnit.assertFailure ("no text came back: " <> ByteString.Char8.unpack seen)) pure first else loop first' (ByteString.takeEnd 2000 (seen <> chunk))
         in loop Nothing ByteString.empty
    arrival <- List.find (>= start) <$> api.arrived >>= maybe (HUnit.assertFailure "the request never reached the API") pure
    pure Timing{toAPI = arrival - start, firstText = firstText - start, whole = end - start}
  where
    streamed = \case
        Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "stream" (Aeson.Bool True) object)
        other -> other

sessionProcesses :: FilePath -> IO [FilePath]
sessionProcesses stateDirectory = do
    threads <- Directory.listDirectory "/proc/self/task"
    children <- concat <$> traverse (\thread -> words . ByteString.Char8.unpack <$> ByteString.readFile ("/proc/self/task" </> thread </> "children")) threads
    Monad.filterM (\child -> either (const False) (== Options.workingDirectory stateDirectory) <$> Exception.try @IOError (Directory.getSymbolicLinkTarget ("/proc" </> child </> "cwd"))) children

discardedSteps :: [Differential.Step]
discardedSteps =
    [ Differential.Say "hello"
    , Differential.Say "what is the weather?"
    , Differential.Results [Differential.Answer "sunny"]
    , Differential.Say "and the next two days?"
    , Differential.Results [Differential.Answer "rain", Differential.Answer "snow"]
    , Differential.Send [textPart "two parts", imagePart, textPart "the end"]
    , Differential.Say "a chart?"
    , Differential.Results [Differential.Answer (Aeson.toJSON [textPart "the chart", imagePart])]
    , Differential.Say "and in Rome?"
    , Differential.Results [Differential.Failure "no such city"]
    , Differential.Say "and in Oslo and Bergen?"
    , Differential.Results [Differential.Failure (Aeson.toJSON [textPart "no Oslo", textPart "no Bergen"]), Differential.Answer "ok"]
    , Differential.Say "thanks"
    , Differential.Say "no need to answer"
    , Differential.Say "one more thing"
    , Differential.Say "only think about it"
    , Differential.Say "goodbye"
    ]
  where
    textPart text = Aeson.object ["type" .= ("text" :: Text), "text" .= (text :: Text)]
    imagePart = imageBlock largeImage

discardedReplies :: [FakeAPI.Reply]
discardedReplies =
    [ FakeAPI.message "end_turn" [FakeAPI.thinkingBlock, FakeAPI.textBlock "hi there"]
    , FakeAPI.message "tool_use" [FakeAPI.textBlock "let me look", FakeAPI.callBlock "toolu_w" "mcp__relayer__get_weather" "{\"city\":\"Paris\",\"nested\":{\"a\":[3,2,1],\"z\":1},\"note\":\"na\\u00efve \\u2014 \\u2713\",\"units\":\"c\"}"]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "It is sunny."]
    , FakeAPI.message "tool_use" [FakeAPI.thinkingBlock, FakeAPI.callBlock "toolu_a" "mcp__relayer__get_weather" "{\"day\":\"tomorrow\"}", FakeAPI.callBlock "toolu_b" "mcp__relayer__get_weather" "{\"day\":\"after\"}"]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "rain, then snow"]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "a picture and its ends"]
    , FakeAPI.message "tool_use" [FakeAPI.callBlock "toolu_c" "mcp__relayer__get_weather" "{}"]
    , FakeAPI.message "end_turn" [FakeAPI.thinkingBlock, FakeAPI.textBlock "a chart"]
    , FakeAPI.message "tool_use" [FakeAPI.callBlock "toolu_r" "mcp__relayer__get_weather" "{\"city\":\"Rome\"}"]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "no weather there"]
    , FakeAPI.message "tool_use" [FakeAPI.callBlock "toolu_o" "mcp__relayer__get_weather" "{\"city\":\"Oslo\"}", FakeAPI.callBlock "toolu_p" "mcp__relayer__get_weather" "{\"city\":\"Bergen\"}"]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "mixed"]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "you're welcome"]
    , FakeAPI.message "end_turn" []
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "yes?"]
    , FakeAPI.message "end_turn" [FakeAPI.thinkingBlock]
    , FakeAPI.message "end_turn" [FakeAPI.textBlock "bye"]
    ]

resultsOf :: Aeson.Value -> IO [Aeson.Value]
resultsOf output = do
    let asked = [user "what is the weather?"]
    requests <- throughRelayer [FakeAPI.message "tool_use" [FakeAPI.toolBlock "mcp__relayer__get_weather"]] \fixture -> do
        (_, called) <- ask fixture (withTools (conversation asked))
        let echoed = Aeson.object ["role" .= ("assistant" :: Text), "content" .= field' "content" called]
            result = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_01" :: Text), "content" .= output]]]
        Monad.void (ask fixture (withTools (conversation (asked <> [echoed, result]))))
    pure [field' "content" block | request <- take 1 (reverse requests), message <- take 1 (reverse (elements (field "messages" request))), block <- elements (field "content" message), field "type" block == Just "tool_result"]

largeImage :: Text
largeImage = "iVBORw0KGgoAAAANSUhEUgAAC7gAAAu4AQAAAABZbsjUAAAEXElEQVR42u3BgQAAAADDoPlTX+AIVQE" <> Text.replicate 1455 "A" <> "B8Azc/AAE5coAeAAAAAElFTkSuQmCC"

imageBlock :: Text -> Aeson.Value
imageBlock image = Aeson.object ["type" .= ("image" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= ("image/png" :: Text), "data" .= image]]

imageData :: Aeson.Value -> [Text]
imageData content = [image | block <- elements (Just content), Aeson.String image <- [field' "data" (field' "source" block)]]

neverMentions :: [Text] -> [Aeson.Value] -> IO ()
neverMentions texts requests =
    Monad.forM_ requests \request ->
        Monad.forM_ texts \text ->
            HUnit.assertBool ("a request mentions " <> show text <> ": " <> Text.unpack (render request)) (not (text `Text.isInfixOf` render request))

render :: Aeson.Value -> Text
render = Text.pack . ByteString.Lazy.Char8.unpack . Aeson.encode

field :: Key -> Aeson.Value -> Maybe Aeson.Value
field key = \case
    Aeson.Object object -> Aeson.KeyMap.lookup key object
    _ -> Nothing

elements :: Maybe Aeson.Value -> [Aeson.Value]
elements = \case
    Just (Aeson.Array array) -> Foldable.toList array
    _ -> []

systemTexts :: Aeson.Value -> [Text]
systemTexts request = [text | block <- elements (field "system" request), Just (Aeson.String text) <- [field "text" block]]

messageTexts :: Aeson.Value -> [(Text, [Text])]
messageTexts request = [(role, concatMap blockTexts content) | message <- elements (field "messages" request), Just (Aeson.String role) <- [field "role" message], let content = case field "content" message of Just text@(Aeson.String _) -> [text]; other -> elements other]

blockTexts :: Aeson.Value -> [Text]
blockTexts = \case
    Aeson.String text -> [text]
    Aeson.Array blocks -> concatMap blockTexts blocks
    block ->
        [text | Just (Aeson.String text) <- [field "text" block]] <> case field "content" block of
            Just (Aeson.String text) -> [text]
            other -> concatMap blockTexts (elements other)

field' :: Key -> Aeson.Value -> Aeson.Value
field' key = Maybe.fromMaybe Aeson.Null . field key

withTools :: Aeson.Value -> Aeson.Value
withTools = withToolList [Aeson.object ["name" .= ("get_weather" :: Text), "description" .= ("the weather" :: Text), "input_schema" .= Aeson.object ["type" .= ("object" :: Text)]]]

withToolList :: [Aeson.Value] -> Aeson.Value -> Aeson.Value
withToolList tools = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "tools" (Aeson.toJSON tools) object)
    other -> other

throughRelayer :: [FakeAPI.Reply] -> (Fixture -> IO ()) -> IO [Aeson.Value]
throughRelayer replies action = snd <$> throughRelayerWith [] replies action

throughRelayerWith :: [(String, String)] -> [FakeAPI.Reply] -> (Fixture -> IO a) -> IO (a, [Aeson.Value])
throughRelayerWith variables replies action = withSetup variables replies \setup -> do
    result <- withFixture (\configuration -> configuration{claude = setup.configuration.claude}) action
    (,) result <$> setup.api.received

apiErrors :: [(FakeAPI.Reply, Int, Text, Text)]
apiErrors =
    [ (FakeAPI.refusal 400 "invalid_request_error" "prompt is too long: 250000 tokens > 200000 maximum", 400, "invalid_request_error", "Prompt is too long")
    , (FakeAPI.refusal 400 "invalid_request_error" "messages.0.content: something is off", 400, "invalid_request_error", "something is off")
    , (FakeAPI.refusal 429 "rate_limit_error" "slow down", 429, "rate_limit_error", "")
    , (FakeAPI.refusal 401 "authentication_error" "invalid x-api-key", 401, "authentication_error", "")
    ]

titled :: FakeAPI.Block
titled = (Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= ("" :: Text), "signature" .= ("" :: Text)], [title "Counting the sacks.\n", title "", title "Checking the count.\n", Aeson.object ["type" .= ("signature_delta" :: Text), "signature" .= ("EqQBCgIYAhIM" :: Text)]])
  where
    title text = Aeson.object ["type" .= ("thinking_delta" :: Text), "thinking" .= (text :: Text)]

data Setup = Setup {api :: FakeAPI.FakeAPI, configuration :: Configuration, directory :: FilePath}

withSetup :: [(String, String)] -> [FakeAPI.Reply] -> (Setup -> IO a) -> IO a
withSetup variables replies action = Temp.withSystemTempDirectory "claude-code" \directory -> FakeAPI.withFakeAPI replies \api -> do
    real <- Environment.lookupEnv "RELAYER_CLAUDE" >>= maybe (ioError (userError "RELAYER_CLAUDE is not set: the dev shell of the flake sets it to the patched Claude Code")) pure
    let exports = ["export " <> name <> "=" <> show value | (name, value) <- ("ANTHROPIC_BASE_URL", Text.unpack api.baseURL) : [("ANTHROPIC_API_KEY", "not-a-key") | "CLAUDE_CODE_OAUTH_TOKEN" `notElem` map fst variables] <> variables]
    claude <- writeScript (directory </> "claude") (unlines (exports <> ["echo started >> " <> show (directory </> "launches"), "exec " <> show real <> " \"$@\""]))
    rateLimits <- IORef.newIORef mempty
    action
        Setup
            { api
            , directory
            , configuration =
                Configuration
                    { stateDirectory = directory </> "state"
                    , bridge = directory </> "state" </> "bridge.sock"
                    , backend = ClaudeCode
                    , claude
                    , agy = "unused"
                    , shimCommand = ["unused"]
                    , apiKey = ""
                    , oauthTokenFile = Nothing
                    , idleGrace = 60
                    , cacheLifetime = 3600
                    , refreshes = 0
                    , toolTimeout = 60
                    , rateLimits
                    , report = \_ -> pure ()
                    }
            }

running :: [(String, String)] -> [Messages.Message] -> [FakeAPI.Reply] -> (FakeAPI.FakeAPI -> Process.Process -> IO ()) -> IO [Aeson.Value]
running variables seed replies action = withSetup variables replies \setup -> do
    resume <- if null seed then pure Nothing else Just <$> Transcript.write setup.configuration.stateDirectory "claude-haiku-5-5" seed
    let launch =
            Process.launch
                Process.Launch
                    { configuration = setup.configuration
                    , model = "claude-haiku-5-5"
                    , systemPrompt = "You are a test assistant."
                    , effort = Nothing
                    , thinking = Messages.ThinkingDefault
                    , display = Messages.Summarized
                    , maxTokens = Nothing
                    , hasTools = False
                    , wait = Nothing
                    , bridgeKey = "key"
                    , resume
                    , fork = False
                    , continuing = False
                    }
    Exception.bracket launch Process.stop (action setup.api)
    setup.api.received

finishes :: Process.Process -> IO ()
finishes process = Timeout.timeout 60000000 loop >>= maybe (HUnit.assertFailure "Claude Code didn't finish its turn") pure
  where
    loop =
        Process.next process >>= \case
            Process.Line (Stream.Finished _) -> pure ()
            Process.Ended reason -> HUnit.assertFailure ("Claude Code ended: " <> Text.unpack reason)
            _ -> loop

interrupted :: IO [Aeson.Value]
interrupted = withSetup [] [(FakeAPI.message "end_turn" [FakeAPI.textBlock "slow"]){FakeAPI.delay = 5000000}] \setup -> do
    inherited <- Environment.getEnvironment
    let arguments = ["--print", "--input-format=stream-json", "--output-format=stream-json", "--verbose", "--model=claude-haiku-5-5", "--system-prompt=You are a test assistant.", "--tools=", "--setting-sources=", "--strict-mcp-config"]
        environment = ("HOME", setup.directory) : ("CLAUDE_CONFIG_DIR", setup.directory </> "config") : inherited
        command = (System.Process.proc setup.configuration.claude arguments){System.Process.cwd = Just setup.directory, System.Process.env = Just environment, System.Process.std_in = System.Process.CreatePipe, System.Process.std_out = System.Process.CreatePipe}
    Exception.bracket (System.Process.createProcess command) (\(_, _, _, handle) -> System.Process.terminateProcess handle) \case
        (Just input, Just output, _, _) -> do
            results <- STM.newTVarIO (0 :: Int)
            let say line = ByteString.Char8.hPutStrLn input line >> IO.hFlush input
                userLine text = "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":\"" <> text <> "\"}}"
                countResults = Monad.forever do
                    line <- ByteString.Char8.hGetLine output
                    Monad.when ("\"type\":\"result\"" `ByteString.isInfixOf` line) (STM.atomically (STM.modifyTVar' results (+ 1)))
            Async.withAsync countResults \_ -> do
                say (userLine "first")
                waitUntil ((>= 1) . length <$> setup.api.received)
                say "{\"type\":\"control_request\",\"request_id\":\"r1\",\"request\":{\"subtype\":\"interrupt\"}}"
                waitUntil ((>= 1) <$> STM.readTVarIO results)
                say (userLine "after the interrupt")
                waitUntil ((>= 2) . length <$> setup.api.received)
                setup.api.received
        _ -> HUnit.assertFailure "Claude Code's standard streams weren't piped"
