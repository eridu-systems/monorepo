-- | Where models come from, and whether one answers.
module Merkavah.Setup.Provider (Provider (..), Key (..), Accepted (..), endpoint, thoughtsAt, companies, Local (..), locals, tried) where

import Control.Exception (onException, try)
import Control.Monad (void, when)
import Data.Aeson (FromJSON, ToJSON, Value, decode, decodeStrict, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as Text
import GHC.Generics (Generic)
import Merkavah.Inference (Effort (Low), Endpoint (..), InferenceFailed (..), Kind (..), Message (User), Part (Text), Request (..), Thoughts (..), infer)
import Merkavah.Inference qualified as Inference
import Merkavah.Setup.Asking (Refusal (..))
import Merkavah.Setup.Program (Directories (..))
import Network.HTTP.Client qualified as HTTP
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.IO.Error (tryIOError)
import System.Posix.Files (setFileCreationMask)
import System.Timeout (timeout)

-- | A company with an API, or a program on this computer, and the model of theirs that an agent has at first.
data Provider = Provider {called, url, model :: Text, kind :: Kind, key :: Maybe Key}
    deriving (Eq, Show)

-- | The variable that has it by custom, where one makes it, and the file that it is kept in.
data Key = Key {variable :: Text, page :: Maybe Text, file :: FilePath}
    deriving (Eq, Show)

-- | A provider that has answered, with the key in the file if it wants one.
data Accepted = Accepted {url, model :: Text, key :: Maybe FilePath}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

endpoint :: Provider -> Maybe FilePath -> Endpoint
endpoint provider file = Endpoint{url = provider.url, key = maybe Inference.NoKey Inference.KeyFile file, kind = provider.kind}

-- | Titles from Anthropic, the only one here whose API is of this kind.
thoughtsAt :: Kind -> Thoughts
thoughtsAt = \case
    Messages -> Titles
    ChatCompletions -> Summaries

-- | Given where Anthropic's API is, without the version.
companies :: Text -> [Provider]
companies anthropic =
    [ Provider{called = "Anthropic", url = anthropic <> "/v1", model = "claude-opus-5-6", kind = Messages, key = Just Key{variable = "ANTHROPIC_API_KEY", page = Just "https://platform.claude.com/settings/keys", file = "anthropic-key"}}
    , Provider{called = "OpenAI", url = "https://api.openai.com/v1", model = "gpt-6.3-astra", kind = ChatCompletions, key = Just Key{variable = "OPENAI_API_KEY", page = Just "https://platform.openai.com/api-keys", file = "openai-key"}}
    , Provider{called = "OpenRouter", url = "https://openrouter.ai/api/v1", model = "anthropic/claude-opus-5.6", kind = ChatCompletions, key = Just Key{variable = "OPENROUTER_API_KEY", page = Just "https://openrouter.ai/settings/keys", file = "openrouter-key"}}
    ]

-- | A program on this computer that has models.
data Local = Local {called, url :: Text, models :: [Text]}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Those that answer, and have a model that talks.
locals :: IO [Local]
locals = do
    manager <- HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 1_000_000}
    let ask (called, url) = do
            request <- HTTP.parseRequest (Text.unpack url <> "/models")
            answer <- try @HTTP.HttpException (HTTP.httpLbs request manager)
            pure case filter (not . ("embed" `Text.isInfixOf`)) . fromMaybe [] . (>>= parseMaybe list) . decode . HTTP.responseBody <$> answer of
                Right models@(_ : _) -> Just Local{called, url, models}
                _ -> Nothing
    catMaybes <$> traverse ask [("Ollama", "http://127.0.0.1:11434/v1"), ("LM Studio", "http://127.0.0.1:1234/v1")]
  where
    list = withObject "models" \answer -> answer .: "data" >>= traverse (withObject "model" (.: "id"))

-- | Asks the model something with the key, which stays, readable by the user alone, only if that is answered.
tried :: Directories -> Provider -> FilePath -> Text -> IO (Either Refusal Accepted)
tried here provider name key = do
    void (setFileCreationMask 0o077)
    createDirectoryIfMissing True here.private
    Text.writeFile file key
    answer <- timeout 120_000_000 (try (infer Request{endpoint = endpoint provider kept, model = provider.model, effort = Low, thoughts = thoughtsAt provider.kind, messages = [User [Text "Say hello."]], tools = [], session = Nothing, maxOutput = Just 2000})) `onException` forget
    case answer of
        Just (Right _) -> Right Accepted{url = provider.url, model = provider.model, key = kept} <$ when (Text.null key) forget
        Just (Left why) -> Left (refusal provider why) <$ forget
        Nothing -> Left (Unanswered (provider.url <> " took the question and gave no answer in two minutes.")) <$ forget
  where
    file = here.private </> name
    kept = if Text.null key then Nothing else Just file
    forget = void (tryIOError (removeFile file))

-- | What went wrong, and what to do.
refusal :: Provider -> InferenceFailed -> Refusal
refusal provider = \case
    Unreachable _ -> Unanswered ("Nothing answers at " <> provider.url <> ". Is this computer online" <> (if isJust (provider.key >>= (.page)) then "" else ", and the address right") <> "? A proxy that opens TLS, as companies have, needs its certificate in this Linux too.")
    APIRefused{status, body}
        | status `elem` [401, 403] -> Wrong ("The key isn't accepted: " <> message body <> "\nCopy it again, whole, or make a new one.")
        | status == 404 -> Wrong ("There is no model " <> provider.model <> " at " <> provider.url <> ", or no such address: " <> message body)
        | status == 402 || "credit" `Text.isInfixOf` Text.toLower body -> Unanswered ("The account has no credit: " <> message body)
        | status == 400 -> Wrong ("It answered with an error (400): " <> message body)
        | otherwise -> Unanswered ("It answered with an error (" <> Text.show status <> "): " <> message body)
    failed -> Unanswered (Text.show failed)
  where
    message body = fromMaybe body (decodeStrict @Value (encodeUtf8 body) >>= parseMaybe (withObject "answer" (.: "error") >=>> withObject "error" (.: "message")))
    first >=>> second = \value -> first value >>= second
