-- | relayer with the real @agy@ (@RELAYER_AGY@), pinned in @nix/agy.nix@, against a stand-in for Google's services ("FakeGemini"): with a Google login, as relayer runs it. It shows what the stand-in "FakeAgy" can't show, which is what the CLI does with the files and arguments relayer gives it and what it sends the model.
module AgySpec (tests) where

import Control.Monad (forM_)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import EitherLogin
import FakeGemini qualified
import Fixture
import RealAgy
import Relayer.Configuration (Configuration (..))
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Timeout qualified as Timeout
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "agy"
        $ eitherLogin
            Login
                { with = withAgy
                , path = "/v1internal:streamGenerateContent"
                , model = "gemini-3.8-flash-low"
                , levelOf = \level -> if level == "XHIGH" then "HIGH" else level
                , stringType = "STRING"
                , tries = 4
                }
            <> [ HUnit.testCase "a later request of the session has its own limit and level" $ withAgy \gemini fixture -> do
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
               ]
