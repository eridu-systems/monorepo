-- | The real @agy@, the executable of @RELAYER_AGY@, before a stand-in for Google's services. It learns where that is from a script of its own, so tests can run at once.
module RealAgy (
    withAgy,
    withKeyedAgy,
    withKeyedCLI,
    flash,
    calledWeather,
    weatherResult,
    withToolList,
    neon,
    withMaxTokens,
    contents,
    modelRequests,
    jsonText,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text.Encoding qualified as Text.Encoding
import FakeGemini qualified
import Fixture
import Relayer.Configuration (Configuration (..))
import ScriptSupport (writeScript)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp

-- | The CLI with a Google login. It asks Google for other things than the model, at addresses of its own, which a proxy that isn't there keeps it from.
withAgy :: (FakeGemini.Gemini -> Fixture -> IO a) -> IO a
withAgy action = withCLI (\port -> "HTTPS_PROXY=http://127.0.0.1:9 CLOUD_CODE_URL=http://127.0.0.1:" <> show port) \gemini agy ->
    withFixture (\configuration -> configuration{agy}) \fixture -> do
        let home = fixture.configuration.stateDirectory </> "agy" </> ".gemini" </> "antigravity-cli"
        Directory.createDirectoryIfMissing True home
        ByteString.Lazy.writeFile (home </> "antigravity-oauth-token") (Aeson.encode FakeGemini.login)
        action gemini fixture

-- | The CLI with the API key of the environment.
withKeyedAgy :: (FakeGemini.Gemini -> Fixture -> IO a) -> IO a
withKeyedAgy action = withKeyedCLI \gemini agy -> withFixture (\configuration -> configuration{agy}) (action gemini)

-- | The path of the CLI with the API key of the environment, for a relayer yet to be started.
withKeyedCLI :: (FakeGemini.Gemini -> FilePath -> IO a) -> IO a
withKeyedCLI = withCLI \port -> "GOOGLE_GEMINI_BASE_URL=http://127.0.0.1:" <> show port

withCLI :: (Int -> String) -> (FakeGemini.Gemini -> FilePath -> IO a) -> IO a
withCLI variables action = Temp.withSystemTempDirectory "relayer-agy" \directory -> do
    real <- Environment.lookupEnv "RELAYER_AGY" >>= maybe (ioError (userError "RELAYER_AGY names no agy: run the tests in the dev shell")) pure
    FakeGemini.withGemini \gemini ->
        writeScript (directory </> "agy") (unlines ["export " <> variables gemini.port, "exec " <> show real <> " \"$@\""]) >>= action gemini

flash :: [Aeson.Value] -> Aeson.Value
flash = withModel "gemini-3.8-flash" . conversation

calledWeather, weatherResult :: Aeson.Value
calledWeather = Aeson.object ["role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_1" :: Text), "name" .= ("get_weather" :: Text), "input" .= Aeson.object ["city" .= ("Paris" :: Text)]]]]
weatherResult = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= ("toolu_1" :: Text), "content" .= ("sunny" :: Text)]]]

withToolList :: [Aeson.Value] -> Aeson.Value -> Aeson.Value
withToolList tools = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "tools" (Aeson.toJSON tools) object)
    other -> other

neon :: [Aeson.Value] -> Aeson.Value
neon = withModel "gemini-4-neon" . conversation

withMaxTokens :: Maybe Int -> Aeson.Value -> Aeson.Value
withMaxTokens limit = \case
    Aeson.Object object -> Aeson.Object (maybe (Aeson.KeyMap.delete "max_tokens") (Aeson.KeyMap.insert "max_tokens" . Aeson.toJSON) limit object)
    other -> other

contents :: Aeson.Value -> [Aeson.Value]
contents request = case request ! "contents" of
    Aeson.Array values -> foldr (:) [] values
    _ -> []

modelRequests :: FakeGemini.Gemini -> IO [Aeson.Value]
modelRequests gemini = filter (not . null . FakeGemini.toolNames) <$> FakeGemini.requests gemini

jsonText :: Aeson.Value -> Text
jsonText = Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode
