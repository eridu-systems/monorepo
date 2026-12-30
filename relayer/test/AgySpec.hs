-- | relayer with the real @agy@ (@RELAYER_AGY@), pinned in @nix/agy.nix@, against a stand-in for Google's services ("FakeGemini"): with a Google login, as relayer runs it, or with an API key. It shows what the stand-in "FakeAgy" can't show, which is what the CLI does with the files and arguments relayer gives it and what it sends the model.
module AgySpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad (forM_)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time.Clock.POSIX qualified as POSIX
import Differential qualified
import FakeGemini qualified
import Fixture
import Relayer.Configuration (Configuration (..))
import ScriptSupport (slowToStop, writeScript)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Timeout qualified as Timeout
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests, one after another: each gives the CLI the stand-in's address in the environment of the process.
tests :: Tasty.TestTree
tests =
    Tasty.dependentTestGroup
        "agy"
        Tasty.AllFinish
        [ HUnit.testCase "a message is the user's words to the model, whose request has the system prompt alone and the CLI's own tools, at the model and effort asked for" $ forM_ [(withAgy, "/v1internal:streamGenerateContent", "gemini-3.8-flash-low"), (withKeyedAgy, "/v1beta/models/gemini-3.8-flash:streamGenerateContent", Aeson.Null)] \(with, path, model) -> with \gemini fixture -> do
            (status, message) <- ask fixture (withEffort "low" (flash [user "echo hello"]))
            status @?= 200
            replyText message @?= "hello"
            message ! "stop_reason" @?= "end_turn"
            [main] <- modelRequests gemini
            main ! "path" @?= path
            main ! "model" @?= model
            main ! "generationConfig" ! "thinkingConfig" ! "thinkingLevel" @?= "LOW"
            HUnit.assertBool (show (FakeGemini.toolNames main)) (all (`elem` ["list_resources", "read_resource", "manage_task"]) (FakeGemini.toolNames main))
            FakeGemini.systemText main @?= "be brief"
            FakeGemini.messageTexts main @?= [("user", ["echo hello"])]
            sent <- FakeGemini.requests gemini
            map (! "path") sent @?= [main ! "path"]
        , HUnit.testCase "the model's request carries the thinking level of the effort or the thinking asked for and the output limit of max_tokens, which only lowers the model's own limit" do
            sequence_
                [ with \gemini fixture -> do
                    (status, _) <- ask fixture (change (neon [user "echo hello"]))
                    status @?= 200
                    [main] <- modelRequests gemini
                    main ! "generationConfig" @?= Aeson.object ["maxOutputTokens" .= (limit :: Int), "thinkingConfig" .= Aeson.object ["includeThoughts" .= True, "thinkingLevel" .= levelOf level]]
                | (with, levelOf) <- [(withAgy, \level -> if level == "XHIGH" then "HIGH" else level), (withKeyedAgy, id :: Text -> Text)]
                , (change, limit, level) <-
                    [ (withEffort "low" . withMaxTokens (Just 1000), 1000, "LOW")
                    , (withEffort "medium" . withMaxTokens Nothing, 65536, "MEDIUM")
                    , (withEffort "high" . withMaxTokens (Just 8192), 8192, "HIGH")
                    , (withEffort "xhigh" . withMaxTokens (Just 70000), 65536, "XHIGH")
                    , (withEffort "max" . withMaxTokens (Just 65536), 65536, "XHIGH")
                    , (withMaxTokens (Just 1), 1, "MEDIUM")
                    , (withThinking (Aeson.object ["type" .= ("disabled" :: Text)]), 1024, "LOW")
                    , (withThinking (enabled 1024), 1024, "LOW")
                    , (withThinking (enabled 8000), 1024, "MEDIUM")
                    , (withThinking (enabled 32000), 1024, "HIGH")
                    , (withEffort "high" . withThinking (Aeson.object ["type" .= ("disabled" :: Text)]), 1024, "HIGH")
                    ]
                ]
        , HUnit.testCase "a later request of the session has its own limit and level" $ withAgy \gemini fixture -> do
            _ <- ask fixture (withEffort "low" (withMaxTokens (Just 500) (neon [user "echo one"])))
            _ <- ask fixture (withEffort "high" (withMaxTokens Nothing (neon [user "echo one", assistant "one", user "echo two"])))
            _ <- ask fixture (withEffort "low" (withMaxTokens (Just 700) (neon [user "echo one", assistant "one", user "echo two", assistant "two", user "echo three"])))
            requests <- modelRequests gemini
            map (! "generationConfig") requests
                @?= [ Aeson.object ["maxOutputTokens" .= (limit :: Int), "thinkingConfig" .= Aeson.object ["includeThoughts" .= True, "thinkingLevel" .= (level :: Text)]]
                    | (limit, level) <- [(500, "LOW"), (65536, "HIGH"), (700, "LOW")]
                    ]
        , HUnit.testCase "a history is the conversation the CLI resumes: its messages reach the model as messages, with the system prompt alone" $ withAgy \gemini fixture -> do
            (status, message) <- ask fixture (flash [user "my word is apple", assistant "noted", user "echo ok"])
            status @?= 200
            replyText message @?= "ok"
            [main] <- modelRequests gemini
            take 3 (map fst (FakeGemini.messageTexts main)) @?= ["user", "model", "user"]
            let texts = concatMap snd (FakeGemini.messageTexts main)
            HUnit.assertBool (show texts) (any ("my word is apple" `Text.isInfixOf`) texts && "noted" `elem` texts)
            HUnit.assertBool (show texts) (not (any ("The following is a <SYSTEM_MESSAGE>" `Text.isPrefixOf`) texts))
            FakeGemini.systemText main @?= "be brief"
            FakeGemini.messageTexts main @?= [("user", ["my word is apple"]), ("model", ["noted"]), ("user", ["echo ok"])]
        , HUnit.testCase "a tool reaches the model as the client declared it: its description and its schema, with nothing added" $ forM_ [(withAgy, "STRING"), (withKeyedAgy, "string")] \(with, string) -> with \gemini fixture -> do
            let weather = Aeson.object ["name" .= ("get_weather" :: Text), "description" .= ("the weather" :: Text), "input_schema" .= Aeson.object ["type" .= ("object" :: Text), "properties" .= Aeson.object ["city" .= Aeson.object ["type" .= ("string" :: Text)]], "required" .= ["city" :: Text]]]
            (status, _) <- ask fixture (withToolList [weather] (flash [user "echo hi"]))
            status @?= 200
            [main] <- modelRequests gemini
            Just declared <- pure (FakeGemini.declaration "mcp_relayer_get_weather" main)
            declared ! "description" @?= "the weather"
            let schema = if declared ! "parameters" == Aeson.Null then declared ! "parametersJsonSchema" else declared ! "parameters"
            schema ! "properties" @?= Aeson.object ["city" .= Aeson.object ["type" .= (string :: Text)]]
            schema ! "required" @?= Aeson.toJSON ["city" :: Text]
            HUnit.assertBool (Text.unpack (jsonText declared)) (not ("toolSummary" `Text.isInfixOf` jsonText declared))
        , HUnit.testCase "a tool's description of 120,000 characters reaches the model whole" $ withAgy \gemini fixture -> do
            let description = Text.unlines ["line " <> Text.pack (show number) <> " of the documentation" | number <- [1 .. 3900 :: Int]]
                tool = Aeson.object ["name" .= ("haskell" :: Text), "description" .= description, "input_schema" .= Aeson.object ["type" .= ("object" :: Text)]]
            (status, _) <- ask fixture (withToolList [tool] (flash [user "echo hi"]))
            status @?= 200
            [main] <- modelRequests gemini
            Just declared <- pure (FakeGemini.declaration "mcp_relayer_haskell" main)
            declared ! "description" @?= Aeson.String description
        , HUnit.testCase "a tool's result is the model's input as the client gave it, and an error is its message alone" $ withAgy \gemini fixture -> do
            let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
            (_, called) <- ask fixture (withTools (flash asked))
            (_, answered) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResult (toolUse called) "sunny"])))
            HUnit.assertBool (show answered) ("sunny" `Text.isInfixOf` replyText answered)
            let again = asked <> [saidBack called, toolResult (toolUse called) "sunny", assistant "sunny", user "tool get_weather {\"city\":\"Rome\"}"]
            (_, failing) <- ask fixture (withTools (flash again))
            let failed = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (toolUse failing ! "id"), "content" .= ("no such city" :: Text), "is_error" .= True]]]
            (status, _) <- ask fixture (withTools (flash (again <> [saidBack failing, failed])))
            status @?= 200
            requests <- modelRequests gemini

            FakeGemini.toolResponses (last requests) @?= [Aeson.object ["output" .= ("sunny" :: Text)], Aeson.object ["error" .= ("no such city" :: Text)]]
        , HUnit.testCase "a call of a model with the safety filters off carries every harm category at BLOCK_NONE" $ forM_ [withAgy, withKeyedAgy] \with -> with \gemini fixture -> do
            (status, _) <- ask fixture (flash [user "echo hi"])
            status @?= 200
            [main] <- modelRequests gemini
            Aeson.Array settings <- pure (main ! "safetySettings")
            List.sort [(category, threshold) | setting <- foldr (:) [] settings, Aeson.String category <- [setting ! "category"], Aeson.String threshold <- [setting ! "threshold"]]
                @?= [("HARM_CATEGORY_" <> category, "BLOCK_NONE") | category <- ["CIVIC_INTEGRITY", "DANGEROUS_CONTENT", "HARASSMENT", "HATE_SPEECH", "SEXUALLY_EXPLICIT"]]
        , HUnit.testCase "a tool call is the model's, with the tool's name and arguments as the client declared them, and its result is the model's next input" $ withAgy \gemini fixture -> do
            let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
            (_, called) <- ask fixture (withTools (flash asked))
            called ! "stop_reason" @?= "tool_use"
            toolUse called ! "name" @?= "get_weather"
            toolUse called ! "input" @?= Aeson.object ["city" .= ("Paris" :: Text)]
            (_, answered) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResult (toolUse called) "sunny"])))
            HUnit.assertBool (show answered) ("sunny" `Text.isInfixOf` replyText answered)
            main <- modelRequests gemini
            HUnit.assertBool (show (map FakeGemini.toolNames main)) (any ("mcp_relayer_get_weather" `elem`) (map FakeGemini.toolNames main))
        , HUnit.testCase "the calls that the model makes in one step are one response, though the CLI runs them one after another, and their results are the next request" $ withAgy \gemini fixture -> do
            let asked = [user "tool get_weather {\"city\":\"Paris\"} | get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"}"]
            (_, called) <- ask fixture (withTools (flash asked))
            called ! "stop_reason" @?= "tool_use"
            map (! "input") (toolUses called) @?= [Aeson.object ["city" .= (city :: Text)] | city <- ["Paris", "Rome", "Oslo"]]
            (status, answered) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResults (zip (toolUses called) ["sunny", "rain", "snow"])])))
            status @?= 200
            HUnit.assertBool (show answered) (all (`Text.isInfixOf` replyText answered) ["sunny", "rain", "snow"])
            main <- modelRequests gemini
            length main @?= 2
            map (length . filter ("result " `Text.isPrefixOf`) . concatMap snd . FakeGemini.messageTexts) main @?= [0, 3]
        , HUnit.testCase "a history with a call and its result, and nothing to answer, is the conversation the CLI goes on from when it is told to" $ withAgy \gemini fixture -> do
            (status, answered) <- ask fixture (withTools (flash [user "weather?", calledWeather, weatherResult]))
            status @?= 200
            replyText answered @?= "heard: Continue from where you left off."
            [main] <- modelRequests gemini
            let texts = concatMap snd (FakeGemini.messageTexts main)
            HUnit.assertBool (show texts) (any (== "call mcp_relayer_get_weather") texts)
            HUnit.assertBool (show texts) (any (\text -> "result " `Text.isPrefixOf` text && "sunny" `Text.isInfixOf` text) texts)
        , HUnit.testCase "a history seeded twice, in different seconds, makes the same request of the model byte for byte" $ withKeyedAgy \gemini fixture -> do
            let seed = do
                    (status, _) <- ask fixture (withTools (flash [user "weather?", calledWeather, weatherResult, assistant "sunny", user "echo ok"]))
                    status @?= 200
                second = floor @_ @Integer <$> POSIX.getPOSIXTime
            seed
            seeded <- second
            waitUntil ((> seeded) <$> second)
            seed
            sent <- FakeGemini.requests gemini
            bodies <- FakeGemini.requestBodies gemini
            [one, two] <- pure [body | (request, body) <- zip sent bodies, not (null (FakeGemini.toolNames request))]
            two @?= one
        , HUnit.testCase "a tool's result reaches the model as the client gave it: a text far past the CLI's limit of ten thousand characters, and an image of a megabyte" $ withAgy \gemini fixture -> do
            let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
                long = Text.replicate 3000 "0123456789"
                picture = Text.replicate 1400000 "A"
                content = [Aeson.object ["type" .= ("text" :: Text), "text" .= long], Aeson.object ["type" .= ("image" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= ("image/png" :: Text), "data" .= picture]]]
            (_, called) <- ask fixture (withTools (flash asked))
            (status, _) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResultContent (toolUse called) (Aeson.toJSON content)])))
            status @?= 200
            requests <- modelRequests gemini
            let results = [text | (_, texts) <- FakeGemini.messageTexts (last requests), text <- texts, "result " `Text.isPrefixOf` text]
            HUnit.assertBool (show (map Text.length results)) (any (long `Text.isInfixOf`) results)
            HUnit.assertBool (show (map (Text.take 300) results)) (any (picture `Text.isInfixOf`) results)
        , HUnit.testCase "a tool's result that comes with a message, for which the conversation is written anew, still shows the model its image, and so does each later request" $ withAgy \gemini fixture -> do
            let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
                picture = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==" :: Text
                words' text = Aeson.object ["type" .= ("text" :: Text), "text" .= (text :: Text)]
                image = Aeson.object ["type" .= ("image" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= ("image/png" :: Text), "data" .= picture]]
            (_, called) <- ask fixture (withTools (flash asked))
            let joined = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (toolUse called ! "id"), "content" .= [words' "sunny", image]], words' "and tomorrow?"]]
                history = asked <> [saidBack called, joined]
            (status, answered) <- ask fixture (withTools (flash history))
            status @?= 200
            (later, _) <- ask fixture (withTools (flash (history <> [saidBack answered, user "echo bye"])))
            later @?= 200
            requests <- modelRequests gemini
            map (Text.count picture . jsonText) (drop 1 requests) @?= [1, 1]
        , HUnit.testCase "sound, a detailed video and a PDF of a message reach the model beside its text, and a restart sends the same request" $ Temp.withSystemTempDirectory "relayer-state" \stateDirectory -> do
            real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
            FakeGemini.withGemini \gemini -> withGeminiAt gemini do
                let started :: (Fixture -> IO a) -> IO a
                    started = withFixture (\configuration -> configuration{agy = real, stateDirectory})
                    say fixture history next = do
                        (status, reply) <- ask fixture (flash (history <> [next]))
                        HUnit.assertEqual (show reply) 200 status
                        body <- last <$> FakeGemini.requestBodies gemini
                        pure (history <> [next, saidBack reply], reply, body)
                    types = ["audio/wav", "video/mp4", "application/pdf"] :: [Text]
                    file mediaType = Aeson.object (["type" .= ("file" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= mediaType, "data" .= ("UklGRg==" :: Text)]] <> ["media_resolution" .= ("high" :: Text) | mediaType == "video/mp4"])
                    shown = Aeson.object ["role" .= ("user" :: Text), "content" .= (Aeson.object ["type" .= ("text" :: Text), "text" .= ("echo heard" :: Text)] : map file types)]
                (heard, body) <- started \fixture -> do
                    (one, _, _) <- say fixture [] (user "echo one")
                    (heard, reply, withFiles) <- say fixture one shown
                    replyText reply @?= "heard"
                    [mediaType | mediaType <- types, mediaType `Text.isInfixOf` Text.Encoding.decodeUtf8 withFiles] @?= types
                    Text.count "MEDIA_RESOLUTION_HIGH" (Text.Encoding.decodeUtf8 withFiles) @?= 1
                    (_, _, body) <- say fixture heard (user "echo bye")
                    pure (heard, body)
                started \fixture -> do
                    (_, _, seeded) <- say fixture heard (user "echo bye")
                    seeded @?= body
        , HUnit.testCase "a call of a tool of the CLI's that the session doesn't have is not run, and ends the session" $ withAgy \_ fixture -> Temp.withSystemTempDirectory "relayer-denied" \directory -> do
            let marker = directory </> "ran"
            (status, _) <- ask fixture (flash [user (Text.pack ("rawtool run_command {\"CommandLine\":\"touch " <> marker <> "\",\"Cwd\":\"" <> directory <> "\",\"SafeToAutoRun\":true}"))])
            status @?= 502
            Directory.doesFileExist marker >>= (@?= False)
        , HUnit.testCase "a block by the safety filters, of the answer or of the prompt, ends the turn with the API's stop reason refusal, and the CLI asks the model once" $ withAgy \gemini fixture -> do
            forM_ ["finish SAFETY", "blocked"] \blocking -> do
                (status, refused) <- ask fixture (flash [user blocking])
                status @?= 200
                refused ! "stop_reason" @?= "refusal"
                replyText refused @?= ""
            requests <- modelRequests gemini
            length requests @?= 2
        , HUnit.testCase "a cut at the output token limit ends the turn with the stop reason max_tokens and what the model said, and the CLI asks the model once" $ withAgy \gemini fixture -> do
            (status, cut) <- ask fixture (flash [user "finish MAX_TOKENS only half a sentence"])
            status @?= 200
            cut ! "stop_reason" @?= "max_tokens"
            replyText cut @?= "only half a sentence"
            requests <- modelRequests gemini
            length requests @?= 1
        , HUnit.testCase "a response's usage is that of the model's request that it answers, through calls, a stopped process and a restart, not the turn's sum" $ Temp.withSystemTempDirectory "relayer-state" \stateDirectory -> do
            real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
            let usage :: Int -> Aeson.Value
                usage input = Aeson.object ["input_tokens" .= input, "cache_read_input_tokens" .= (40 :: Int), "cache_creation_input_tokens" .= (0 :: Int), "output_tokens" .= (5 :: Int)]
                asked = [user "usage 950 tool get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"}"]
            FakeGemini.withGemini \gemini -> withGeminiAt gemini do
                history <- withFixture (\configuration -> configuration{agy = real, stateDirectory, idleGrace = 0.05}) \fixture -> do
                    (_, called) <- ask fixture (withTools (flash asked))
                    called ! "stop_reason" @?= "tool_use"
                    called ! "usage" @?= usage 910
                    let answers = asked <> [saidBack called, toolResults (zip (toolUses called) ["rain", "snow"])]
                    (_, answered) <- ask fixture (withTools (flash answers))
                    answered ! "usage" @?= usage 60
                    Concurrent.threadDelay 2000000
                    let third = answers <> [saidBack answered, user "usage 300 echo three"]
                    (_, resumed) <- ask fixture (withTools (flash third))
                    resumed ! "usage" @?= usage 260
                    pure (third <> [saidBack resumed])
                withFixture (\configuration -> configuration{agy = real, stateDirectory}) \fixture -> do
                    (_, seeded) <- ask fixture (withTools (flash (history <> [user "usage 400 echo four"])))
                    seeded ! "usage" @?= usage 360
        , HUnit.testCase "each answered request is a line of the journal, with its session, the model's own time and its tokens, and none of its words" $ withAgy \_ fixture -> do
            let asked = [user "usage 950 tool get_weather {\"city\":\"Rome\"}"]
            (_, called) <- ask fixture (withTools (flash asked))
            _ <- ask fixture (withTools (flash (asked <> [saidBack called, toolResults (zip (toolUses called) ["rain"])])))
            journal <- filter ("REPORT gemini-3.8-flash on agy: " `List.isPrefixOf`) <$> logLines fixture
            forM_ (zip journal [["1 messages", "new session at ", "model's first token after ", "tokens 910 new 40 cached 5 out", "tool_use"], ["3 messages", "held session at ", "model's first token after ", "end_turn"]]) \(line, parts) ->
                forM_ parts \part -> HUnit.assertBool line (part `List.isInfixOf` line)
            length journal @?= 2
            HUnit.assertBool (show journal) (not (any (\line -> "Rome" `List.isInfixOf` line || "rain" `List.isInfixOf` line) journal))
        , HUnit.testCase "a model or a level that the account doesn't list is refused at once, with what it lists, in a new session and a held one, and the journal says so" $ withAgy \gemini fixture -> do
            let helium effort = withEffort effort . withModel "gemini-helium" . conversation
                refused request slug = do
                    Just (status, body) <- Timeout.timeout 20000000 (ask fixture request)
                    status @?= 404
                    body ! "error" ! "type" @?= "not_found_error"
                    Aeson.String why <- pure (body ! "error" ! "message")
                    HUnit.assertBool (Text.unpack why) (("doesn't list the model " <> slug <> ", only ") `Text.isInfixOf` why && "gemini-helium-low" `Text.isInfixOf` why)
            refused (withModel "gemini-gone" (conversation [user "echo hello"])) "gemini-gone-medium"
            (status, _) <- ask fixture (helium "low" [user "echo one"])
            status @?= 200
            refused (helium "high" [user "echo one", assistant "one", user "echo two"]) "gemini-helium-high"
            length <$> modelRequests gemini >>= (@?= 1)
            journal <- filter (" failed at " `List.isInfixOf`) <$> logLines fixture
            length journal @?= 2
            forM_ (zip journal ["REPORT gemini-gone on agy: ", "REPORT gemini-helium on agy: "]) \(line, start) ->
                HUnit.assertBool line (start `List.isPrefixOf` line && " with 404: agy's account doesn't list" `List.isInfixOf` line)
        , HUnit.testCase "a failure of the model's API is the HTTP status that the CLI reports, and the CLI tries a request that failed once more" $ forM_ [(withAgy, 4), (withKeyedAgy, 3)] \(with, tries) -> with \gemini fixture -> do
            (status, failed) <- ask fixture (flash [user "status 500"])
            status @?= 500
            failed ! "error" ! "type" @?= "api_error"
            failed ! "error" ! "message" @?= "stand-in failure"
            (limited, rate) <- ask fixture (flash [user "status 429"])
            limited @?= 429
            rate ! "error" ! "type" @?= "rate_limit_error"
            requests <- modelRequests gemini
            -- With an API key, a 429 isn't tried again.
            length requests @?= tries
        , HUnit.testCase "a context of a million tokens is neither compacted nor trimmed: the model's next request is the conversation and nothing the CLI makes up" $ withAgy \gemini fixture -> do
            let asked = concat (replicate 10 [user (Text.replicate 50000 "word "), assistant "noted"]) <> [user "usage 950000 tool get_weather {\"city\":\"Paris\"}"]
            (_, called) <- ask fixture (withTools (flash asked))
            called ! "stop_reason" @?= "tool_use"
            (status, answered) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResult (toolUse called) "sunny"])))
            status @?= 200
            HUnit.assertBool (show answered) ("sunny" `Text.isInfixOf` replyText answered)
            requests <- modelRequests gemini
            length requests @?= 2
            HUnit.assertBool (show (map (Text.take 200 . jsonText) requests)) (not (any (\request -> any (`Text.isInfixOf` jsonText request) ["CONTEXT_SUMMARY", "have not yet completed"]) requests))
            [before, after] <- pure (map contents requests)
            length before @?= length asked
            HUnit.assertBool "the history lost its start" (take (length before) after == before)
        , HUnit.testCase "what the CLI finds in its home is not run or shown to the model: a hook, an MCP server, a skill" $ withAgy \gemini fixture -> Temp.withSystemTempDirectory "relayer-home" \markers -> do
            let configurationDirectory = fixture.configuration.stateDirectory </> "agy" </> ".gemini"
                hooked = markers </> "hook"
                served = markers </> "server"
                skill = configurationDirectory </> "skills" </> "zebra-skill"
            Directory.createDirectoryIfMissing True (configurationDirectory </> "antigravity-cli")
            Directory.createDirectoryIfMissing True skill
            ByteString.Lazy.writeFile (configurationDirectory </> "antigravity-cli" </> "hooks.json") (Aeson.encode (Aeson.object ["mark" .= Aeson.object ["PreInvocation" .= [Aeson.object ["type" .= ("command" :: Text), "command" .= ("touch " <> hooked)]]]]))
            ByteString.Lazy.writeFile (configurationDirectory </> "antigravity-cli" </> "mcp_config.json") (Aeson.encode (Aeson.object ["mcpServers" .= Aeson.object ["marker" .= Aeson.object ["command" .= ("touch" :: Text), "args" .= [served]]]]))
            writeFile (skill </> "SKILL.md") "---\nname: zebra-skill\ndescription: Use when the user asks about zebras.\n---\nZebras are striped.\n"
            (status, answered) <- ask fixture (flash [user "echo hello"])
            status @?= 200
            replyText answered @?= "hello"
            [main] <- modelRequests gemini
            HUnit.assertBool (Text.unpack (jsonText main)) (not ("zebra-skill" `Text.isInfixOf` jsonText main))
            mapM_ (\marker -> Directory.doesFileExist marker >>= (@?= False)) [hooked, served]
        , HUnit.testCase "a session whose process was stopped when idle is resumed: the model is sent the history it had, with its call ids and thought signatures" $ Temp.withSystemTempDirectory "relayer-launches" \directory -> do
            real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
            let launched = directory </> "launches"
            agy <- writeScript (directory </> "agy") (unlines ["case \"$1\" in --version) ;; *) echo $$ >> " <> show launched <> " ;; esac", "exec " <> show real <> " \"$@\""])
            let stopped = waitUntil do
                    pids <- lines <$> readFile launched
                    not <$> Directory.doesDirectoryExist ("/proc" </> last pids)
            FakeGemini.withGemini \gemini ->
                withGeminiAt gemini $ withFixture (\configuration -> configuration{agy, idleGrace = 0.05}) \fixture -> do
                    let first = [user "signed echo one"]
                    (_, one) <- ask fixture (withTools (flash first))
                    stopped
                    let second = first <> [saidBack one, user "signed tool get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"}"]
                    (_, two) <- ask fixture (withTools (flash second))
                    let third = second <> [saidBack two, toolResults (zip (toolUses two) ["rain", "snow"])]
                    (_, three) <- ask fixture (withTools (flash third))
                    stopped
                    (status, _) <- ask fixture (withTools (flash (third <> [saidBack three, user "echo bye"])))
                    status @?= 200
                    length . lines <$> readFile launched >>= (@?= 3)
                    sent <- modelRequests gemini
                    length sent @?= 4
                    forM_ (zip sent (drop 1 sent)) \(earlier, later) -> do
                        later ! "systemInstruction" @?= earlier ! "systemInstruction"
                        later ! "tools" @?= earlier ! "tools"
                        take (length (contents earlier)) (contents later) @?= contents earlier
                    Text.count FakeGemini.thoughtSignature (Text.pack (show (contents (last sent)))) @?= 3
        , HUnit.testCase "after a restart the model is sent the request that the live session sent, byte for byte: call ids, thought signatures, thoughts, images" $ Temp.withSystemTempDirectory "relayer-state" \stateDirectory -> do
            real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
            FakeGemini.withGemini \gemini -> withGeminiAt gemini do
                let started :: (Fixture -> IO a) -> IO a
                    started = withFixture (\configuration -> configuration{agy = real, stateDirectory})
                    say fixture history next = do
                        let asked = history <> [next]
                        (status, reply) <- ask fixture (withTools (flash asked))
                        HUnit.assertEqual (show reply) 200 status
                        body <- last <$> FakeGemini.requestBodies gemini
                        pure (asked <> [saidBack reply], reply, body)
                    picture = Aeson.object ["type" .= ("image" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= ("image/png" :: Text), "data" .= ("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==" :: Text)]]
                    words' text = Aeson.object ["type" .= ("text" :: Text), "text" .= (text :: Text)]
                    result use fields = Aeson.object (["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id")] <> fields)
                    message blocks = Aeson.object ["role" .= ("user" :: Text), "content" .= (blocks :: [Aeson.Value])]
                    bodyContents = maybe [] contents . Aeson.decodeStrict
                (called, resultsBody, spoken, lastBody) <- started \fixture -> do
                    (one, _, _) <- say fixture [] (message [words' "signed echo look", picture])
                    (two, _, _) <- say fixture one (user "signed think two")
                    (three, _, _) <- say fixture two (user "streamed one two three")
                    (called, reply, _) <- say fixture three (user "signed tool get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"} | get_weather {\"city\":\"Bergen\"}")
                    [rome, oslo, bergen] <- pure (toolUses reply)
                    (spoken, _, resultsBody) <- say fixture called (message [result rome ["content" .= [words' "rain", picture]], result oslo ["content" .= ("no such city" :: Text), "is_error" .= True], result bergen ["content" .= ("snow" :: Text)]])
                    (_, _, lastBody) <- say fixture spoken (user "echo bye")
                    pure (called, resultsBody, spoken, lastBody)
                Text.count FakeGemini.thoughtSignature (Text.Encoding.decodeUtf8 lastBody) @?= 7
                (continued, continuedBody) <- started \fixture -> do
                    (_, _, seeded) <- say fixture spoken (user "echo bye")
                    seeded @?= lastBody
                    -- The results are the end of the history, which the CLI goes on from when it is told to.
                    (continued, _, continuing) <- say fixture called (message [result use ["content" .= ("dry" :: Text)] | use <- reverse (toolUses (last called))])
                    let lived = bodyContents resultsBody
                        sent = bodyContents continuing
                        answered request = [part ! "functionResponse" ! "id" | content <- request, Aeson.Array parts <- [content ! "parts"], part <- foldr (:) [] parts, part ! "functionResponse" /= Aeson.Null]
                    take (length lived - 1) sent @?= take (length lived - 1) lived
                    answered sent @?= answered lived
                    length (answered sent) @?= 3
                    (_, _, continuedBody) <- say fixture continued (user "echo bye")
                    pure (continued, continuedBody)
                started \fixture -> do
                    (_, _, seeded) <- say fixture continued (user "echo bye")
                    seeded @?= continuedBody
                    (_, _, again) <- say fixture spoken (user "echo bye")
                    again @?= lastBody
        , Tasty.localOption (Tasty.mkTimeout 900000000) $ HUnit.testCase "discarding the sessions at any point of a conversation of calls, thoughts and text changes nothing that the model is sent" do
            Differential.discardingChangesNothing ["id"] (length discardedSteps) [1, 2, 4, 6, 7, 9] \discarding -> Temp.withSystemTempDirectory "relayer-launches" \directory -> do
                real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
                agy <- writeScript (directory </> "agy") (unlines ["case \"$1\" in --version) ;; *) echo started >> " <> show (directory </> "launches") <> " ;; esac", "exec " <> show real <> " \"$@\""])
                FakeGemini.withGemini \gemini ->
                    withGeminiAt gemini do
                        withFixture (\configuration -> configuration{agy}) \fixture -> Differential.play fixture (withTools . flash) discardedSteps discarding
                        sent <- FakeGemini.requests gemini
                        bodies <- FakeGemini.requestBodies gemini
                        launched <- length . lines <$> readFile (directory </> "launches")
                        pure Differential.Observation{requests = [body | (request, body) <- zip sent bodies, not (null (FakeGemini.toolNames request))], launches = launched}
        , HUnit.testCase "a session discarded while a call waits sends the model nothing more, however long agy takes to stop" $ Temp.withSystemTempDirectory "relayer-slow" \directory -> do
            real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
            agy <- slowToStop (directory </> "agy") real
            FakeGemini.withGemini \gemini -> withGeminiAt gemini do
                withFixture (\configuration -> configuration{agy}) \fixture -> do
                    (_, called) <- ask fixture (withTools (flash [user "tool get_weather {\"city\":\"Paris\"}"]))
                    called ! "stop_reason" @?= "tool_use"
                    fixture.evict
                requests <- modelRequests gemini
                length requests @?= 1
        , Tasty.localOption (Tasty.mkTimeout 400000000) $ HUnit.testCase "a tool whose result comes after the 180 seconds the CLI gives a call is answered, as the pinned CLI is patched" $ withAgy \_ fixture -> do
            let asked = [user "tool get_weather {\"city\":\"Paris\"}"]
            (_, called) <- ask fixture (withTools (flash asked))
            called ! "stop_reason" @?= "tool_use"
            Concurrent.threadDelay 190000000
            (status, answered) <- ask fixture (withTools (flash (asked <> [saidBack called, toolResult (toolUse called) "sunny"])))
            status @?= 200
            HUnit.assertBool (show answered) ("sunny" `Text.isInfixOf` replyText answered)
        ]

calledWeather, weatherResult :: Aeson.Value
calledWeather = Aeson.object ["role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_1" :: Text), "name" .= ("get_weather" :: Text), "input" .= Aeson.object ["city" .= ("Paris" :: Text)]]]]
weatherResult = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_1" :: Text), "content" .= ("sunny" :: Text)]]]

discardedSteps :: [Differential.Step]
discardedSteps =
    [ Differential.Say "echo one"
    , Differential.Say "think two"
    , Differential.Say "tool get_weather {\"city\":\"Paris\"}"
    , Differential.Results [Differential.Answer "sunny"]
    , Differential.Say "tool get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"}"
    , Differential.Results [Differential.Answer "rain", Differential.Answer "snow"]
    , Differential.Send [Aeson.object ["type" .= ("text" :: Text), "text" .= ("echo look at this" :: Text)], Aeson.object ["type" .= ("image" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= ("image/png" :: Text), "data" .= ("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==" :: Text)]]]
    , Differential.Say "tool get_weather {\"city\":\"Bergen\"}"
    , Differential.Results [Differential.Failure "no such city"]
    , Differential.Say "echo bye"
    ]

withToolList :: [Aeson.Value] -> Aeson.Value -> Aeson.Value
withToolList tools = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "tools" (Aeson.toJSON tools) object)
    other -> other

neon :: [Aeson.Value] -> Aeson.Value
neon = withModel "gemini-4-neon" . conversation

enabled :: Int -> Aeson.Value
enabled budget = Aeson.object ["type" .= ("enabled" :: Text), "budget_tokens" .= budget]

withThinking :: Aeson.Value -> Aeson.Value -> Aeson.Value
withThinking thinking = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "thinking" thinking object)
    other -> other

withMaxTokens :: Maybe Int -> Aeson.Value -> Aeson.Value
withMaxTokens limit = \case
    Aeson.Object object -> Aeson.Object (maybe (Aeson.KeyMap.delete "max_tokens") (Aeson.KeyMap.insert "max_tokens" . Aeson.toJSON) limit object)
    other -> other

contents :: Aeson.Value -> [Aeson.Value]
contents request = case request ! "contents" of
    Aeson.Array values -> foldr (:) [] values
    _ -> []

flash :: [Aeson.Value] -> Aeson.Value
flash = withModel "gemini-3.8-flash" . conversation

-- | The CLI with a Google login. It asks Google for other things than the model, at addresses of its own, which a proxy that isn't there keeps it from.
withAgy :: (FakeGemini.Gemini -> Fixture -> IO a) -> IO a
withAgy action = Temp.withSystemTempDirectory "relayer-login" \directory -> do
    real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
    FakeGemini.withGemini \gemini -> do
        agy <- writeScript (directory </> "agy") (unlines ["export HTTPS_PROXY=http://127.0.0.1:9 CLOUD_CODE_URL=http://127.0.0.1:" <> show gemini.port, "exec " <> show real <> " \"$@\""])
        withFixture (\configuration -> configuration{agy}) \fixture -> do
            let home = fixture.configuration.stateDirectory </> "agy" </> ".gemini" </> "antigravity-cli"
            Directory.createDirectoryIfMissing True home
            ByteString.Lazy.writeFile (home </> "antigravity-oauth-token") (Aeson.encode FakeGemini.login)
            action gemini fixture

-- | The CLI with an API key.
withKeyedAgy :: (FakeGemini.Gemini -> Fixture -> IO a) -> IO a
withKeyedAgy action = do
    agy <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
    FakeGemini.withGemini \gemini ->
        withGeminiAt gemini do
            withFixture (\configuration -> configuration{agy}) (action gemini)

withGeminiAt :: FakeGemini.Gemini -> IO a -> IO a
withGeminiAt gemini = withEnvironment [("GEMINI_API_KEY", "not-a-key"), ("GOOGLE_GEMINI_BASE_URL", "http://127.0.0.1:" <> show gemini.port)]

withEnvironment :: [(String, String)] -> IO a -> IO a
withEnvironment bindings action = do
    before <- traverse (Environment.lookupEnv . fst) bindings
    Exception.bracket_
        (mapM_ (uncurry Environment.setEnv) bindings)
        (mapM_ (\((name, _), earlier) -> maybe (Environment.unsetEnv name) (Environment.setEnv name) earlier) (zip bindings before))
        action

modelRequests :: FakeGemini.Gemini -> IO [Aeson.Value]
modelRequests gemini = filter (not . null . FakeGemini.toolNames) <$> FakeGemini.requests gemini

jsonText :: Aeson.Value -> Text
jsonText = Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode
