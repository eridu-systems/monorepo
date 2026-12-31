-- | How long relayer takes, which nothing is asserted of: it is to be read.
module OverheadSpec (tests) where

import FakeAPI qualified
import Fixture qualified
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.List qualified as List
import Data.Text qualified as Text
import Fixture (Fixture (..), ask, assistant, conversation, user, waitUntil, withFixture, withTools)
import GHC.Clock qualified as Clock
import Network.HTTP.Client qualified as HTTP
import Relayer.ClaudeCode.Options qualified as Options
import System.Directory qualified as Directory
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit qualified as HUnit
import RealClaude
import Relayer.Configuration (Configuration (..))

tests :: Tasty.TestTree
tests = HUnit.testCaseInfo "relayer's overhead over a direct call of the API, for each way a request reaches the model" overhead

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

