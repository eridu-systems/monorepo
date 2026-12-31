-- | What the real @agy@ does with either login, told apart by what differs.
module EitherLogin (Login (..), eitherLogin) where

import Control.Concurrent.Async qualified as Async
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import FakeGemini qualified
import Fixture
import RealAgy
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

data Login = Login
    { with :: (FakeGemini.Gemini -> Fixture -> IO ()) -> IO ()
    , path :: Aeson.Value
    , model :: Aeson.Value
    , levelOf :: Text -> Text
    , stringType :: Text
    , tries :: Int
    -- ^ How often the model is asked where it fails with a 500 and then with a 429.
    }

eitherLogin :: Login -> [Tasty.TestTree]
eitherLogin login =
        [ HUnit.testCase "a message is the user's words to the model, whose request has the system prompt alone and the CLI's own tools, at the model and effort asked for" $ login.with \gemini fixture -> do
            (status, message) <- ask fixture (withEffort "low" (flash [user "echo hello"]))
            status @?= 200
            replyText message @?= "hello"
            message ! "stop_reason" @?= "end_turn"
            [main] <- modelRequests gemini
            main ! "path" @?= login.path
            main ! "model" @?= login.model
            main ! "generationConfig" ! "thinkingConfig" ! "thinkingLevel" @?= "LOW"
            HUnit.assertBool (show (FakeGemini.toolNames main)) (all (`elem` ["list_resources", "read_resource", "manage_task"]) (FakeGemini.toolNames main))
            FakeGemini.systemText main @?= "be brief"
            FakeGemini.messageTexts main @?= [("user", ["echo hello"])]
            sent <- FakeGemini.requests gemini
            map (! "path") sent @?= [main ! "path"]
        , HUnit.testCase "the model's request carries the thinking level of the effort or the thinking asked for and the output limit of max_tokens, which only lowers the model's own limit" do
            Async.mapConcurrently_
                id
                [ login.with \gemini fixture -> do
                    (status, _) <- ask fixture (change (neon [user "echo hello"]))
                    status @?= 200
                    [main] <- modelRequests gemini
                    main ! "generationConfig" @?= Aeson.object ["maxOutputTokens" .= (limit :: Int), "thinkingConfig" .= Aeson.object ["includeThoughts" .= True, "thinkingLevel" .= login.levelOf level]]
                | (change, limit, level) <-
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
        , HUnit.testCase "a tool reaches the model as the client declared it: its description and its schema, with nothing added" $ login.with \gemini fixture -> do
            let weather = Aeson.object ["name" .= ("get_weather" :: Text), "description" .= ("the weather" :: Text), "input_schema" .= Aeson.object ["type" .= ("object" :: Text), "properties" .= Aeson.object ["city" .= Aeson.object ["type" .= ("string" :: Text)]], "required" .= ["city" :: Text]]]
            (status, _) <- ask fixture (withToolList [weather] (flash [user "echo hi"]))
            status @?= 200
            [main] <- modelRequests gemini
            Just declared <- pure (FakeGemini.declaration "mcp_relayer_get_weather" main)
            declared ! "description" @?= "the weather"
            let schema = if declared ! "parameters" == Aeson.Null then declared ! "parametersJsonSchema" else declared ! "parameters"
            schema ! "properties" @?= Aeson.object ["city" .= Aeson.object ["type" .= login.stringType]]
            schema ! "required" @?= Aeson.toJSON ["city" :: Text]
            HUnit.assertBool (Text.unpack (jsonText declared)) (not ("toolSummary" `Text.isInfixOf` jsonText declared))
        , HUnit.testCase "a call of a model with the safety filters off carries every harm category at BLOCK_NONE" $ login.with \gemini fixture -> do
            (status, _) <- ask fixture (flash [user "echo hi"])
            status @?= 200
            [main] <- modelRequests gemini
            Aeson.Array settings <- pure (main ! "safetySettings")
            List.sort [(category, threshold) | setting <- foldr (:) [] settings, Aeson.String category <- [setting ! "category"], Aeson.String threshold <- [setting ! "threshold"]]
                @?= [("HARM_CATEGORY_" <> category, "BLOCK_NONE") | category <- ["CIVIC_INTEGRITY", "DANGEROUS_CONTENT", "HARASSMENT", "HATE_SPEECH", "SEXUALLY_EXPLICIT"]]
        , HUnit.testCase "a failure of the model's API is the HTTP status that the CLI reports, and the CLI tries a request that failed once more" $ login.with \gemini fixture -> do
            ((status, failed), (limited, rate)) <- Async.concurrently (ask fixture (flash [user "status 500"])) (ask fixture (flash [user "status 429"]))
            status @?= 500
            failed ! "error" ! "type" @?= "api_error"
            failed ! "error" ! "message" @?= "stand-in failure"
            limited @?= 429
            rate ! "error" ! "type" @?= "rate_limit_error"
            requests <- modelRequests gemini
            length requests @?= login.tries
        ]

enabled :: Int -> Aeson.Value
enabled budget = Aeson.object ["type" .= ("enabled" :: Text), "budget_tokens" .= budget]

withThinking :: Aeson.Value -> Aeson.Value -> Aeson.Value
withThinking thinking = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "thinking" thinking object)
    other -> other
