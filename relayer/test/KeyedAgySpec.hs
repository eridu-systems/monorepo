-- | relayer with the real @agy@, as in "AgySpec", but with an API key.
module KeyedAgySpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Monad (forM_)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time.Clock.POSIX qualified as POSIX
import Differential qualified
import EitherLogin
import FakeGemini qualified
import Fixture
import RealAgy
import Relayer.Configuration (Configuration (..))
import ScriptSupport (slowToStop, writeScript)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | relayer has the CLI use a key if there is one in the environment, which is this process's.
tests :: Tasty.TestTree
tests =
    Tasty.withResource (Environment.setEnv "GEMINI_API_KEY" "not-a-key") pure . const . Tasty.testGroup "agy with a key" $
        eitherLogin
            Login
                { with = withKeyedAgy
                , path = "/v1beta/models/gemini-3.8-flash:streamGenerateContent"
                , model = Aeson.Null
                , levelOf = id
                , stringType = "string"
                , -- a 429 isn't tried again
                  tries = 3
                }
            <> [ HUnit.testCase "a history seeded twice, in different seconds, makes the same request of the model byte for byte" $ withKeyedAgy \gemini fixture -> do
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
               , HUnit.testCase "sound, a detailed video and a PDF of a message reach the model beside its text, and a restart sends the same request" $ Temp.withSystemTempDirectory "relayer-state" \stateDirectory -> do
                    withKeyedCLI \gemini real -> do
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
               , HUnit.testCase "a response's usage is that of the model's request that it answers, through calls, a stopped process and a restart, not the turn's sum" $ Temp.withSystemTempDirectory "relayer-state" \stateDirectory -> do
                    let usage :: Int -> Aeson.Value
                        usage input = Aeson.object ["input_tokens" .= input, "cache_read_input_tokens" .= (40 :: Int), "cache_creation_input_tokens" .= (0 :: Int), "output_tokens" .= (5 :: Int)]
                        asked = [user "usage 950 tool get_weather {\"city\":\"Rome\"} | get_weather {\"city\":\"Oslo\"}"]
                    withKeyedCLI \_ real -> do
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
               , HUnit.testCase "a session whose process was stopped when idle is resumed: the model is sent the history it had, with its call ids and thought signatures" $ Temp.withSystemTempDirectory "relayer-launches" \directory -> do
                    let launched = directory </> "launches"
                    let stopped = waitUntil do
                            pids <- lines <$> readFile launched
                            not <$> Directory.doesDirectoryExist ("/proc" </> last pids)
                    withKeyedCLI \gemini real -> do
                        agy <- writeScript (directory </> "agy") (unlines ["case \"$1\" in --version) ;; *) echo $$ >> " <> show launched <> " ;; esac", "exec " <> show real <> " \"$@\""])
                        withFixture (\configuration -> configuration{agy, idleGrace = 0.05}) \fixture -> do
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
                    withKeyedCLI \gemini real -> do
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
                        withKeyedCLI \gemini real -> do
                            agy <- writeScript (directory </> "agy") (unlines ["case \"$1\" in --version) ;; *) echo started >> " <> show (directory </> "launches") <> " ;; esac", "exec " <> show real <> " \"$@\""])
                            withFixture (\configuration -> configuration{agy}) \fixture -> Differential.play fixture (withTools . flash) discardedSteps discarding
                            sent <- FakeGemini.requests gemini
                            bodies <- FakeGemini.requestBodies gemini
                            launched <- length . lines <$> readFile (directory </> "launches")
                            pure Differential.Observation{requests = [body | (request, body) <- zip sent bodies, not (null (FakeGemini.toolNames request))], launches = launched}
               , HUnit.testCase "a session discarded while a call waits sends the model nothing more, however long agy takes to stop" $ Temp.withSystemTempDirectory "relayer-slow" \directory -> do
                    withKeyedCLI \gemini real -> do
                        agy <- slowToStop (directory </> "agy") real
                        withFixture (\configuration -> configuration{agy}) \fixture -> do
                            (_, called) <- ask fixture (withTools (flash [user "tool get_weather {\"city\":\"Paris\"}"]))
                            called ! "stop_reason" @?= "tool_use"
                            fixture.evict
                        requests <- modelRequests gemini
                        length requests @?= 1
               ]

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
