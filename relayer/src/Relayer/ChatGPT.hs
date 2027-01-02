-- | OpenAI's models on the plan of a ChatGPT login ("Relayer.ChatGPT.Login"), by the Responses API that Codex asks: no CLI runs and no session is held, as each request has the whole conversation.
--
-- Meant to be imported qualified, as @ChatGPT@.
module Relayer.ChatGPT (
    codex,
    respond,
    model,
    models,
) where

import Codec.Compression.Zstd qualified as Zstd
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.CaseInsensitive qualified as CaseInsensitive
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.UUID qualified as UUID
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Relayer.ChatGPT.Login qualified as Login
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.OpenAI.API qualified as API
import Relayer.OpenAI.Responses.Request qualified as Request
import Relayer.OpenAI.Responses.Response qualified as Response
import Relayer.Prefix qualified as Prefix
import Relayer.RateLimits qualified as RateLimits
import Relayer.Session qualified as Session

-- | The API that a login is for.
codex :: Text
codex = "https://chatgpt.com/backend-api/codex"

-- | Answers the request from the API at the base URL, passing on the plan's usage windows and the model's events as they come. An event may have been passed on before a failure.
respond :: HTTP.Manager -> Text -> Login.Login -> (RateLimits.Windows -> IO ()) -> Messages.Request -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
respond manager baseURL login report request emit =
    calling manager baseURL login (report . windowsOf) "/responses" asked (API.listen emit (Response.begin request.model))
  where
    asked initial =
        initial
            { HTTP.method = "POST"
            , -- Requests of one session-id share a prompt cache; without it, each has its own.
              HTTP.requestHeaders = [("content-type", "application/json"), ("content-encoding", "zstd"), ("accept", "text/event-stream")] <> foldMap (\session -> [("session-id", UUID.toASCIIBytes session)]) (Prefix.conversation request)
            , HTTP.requestBody = HTTP.RequestBodyBS (Zstd.compress 3 (ByteString.Lazy.toStrict (Aeson.encode (Request.body request))))
            }

-- | The usage windows that an answer's headers tell.
windowsOf :: HTTP.ResponseHeaders -> RateLimits.Windows
windowsOf headers = Map.fromList (Maybe.mapMaybe window ["primary", "secondary"])
  where
    window place = do
        name <- number place "window-minutes" >>= (`lookup` [(300, "5h"), (10080, "7d")])
        used <- number place "used-percent"
        reset <- number place "reset-at"
        pure (name, (used / 100, reset))
    number :: ByteString -> ByteString -> Maybe Double
    number place name = lookup (CaseInsensitive.mk ("x-codex-" <> place <> "-" <> name)) headers >>= Aeson.decodeStrict

-- | What OpenAI says of a model for this login, as the Messages API's @GET /v1/models/ID@ says it: the context window that the plan has unless asked for a longer one, which costs more, and the efforts.
model :: HTTP.Manager -> Text -> Login.Login -> Text -> IO (Either Session.Failure Aeson.Value)
model manager baseURL login name = (>>= maybe (Left missing) Right . lookup name . Maybe.mapMaybe (Aeson.Types.parseMaybe described)) <$> listed manager baseURL login
  where
    missing = Session.Rejected{status = 404, kind = Session.kindOfStatus 404, message = "the plan has no model " <> name}
    described = Aeson.withObject "model" \entry -> do
        slug <- entry .: "slug"
        window <- entry .: "context_window"
        levels <- entry .: "supported_reasoning_levels" >>= traverse (.: "effort")
        pure (slug, Aeson.object ["type" .= ("model" :: Text), "id" .= slug, "max_input_tokens" .= (window :: Int), "capabilities" .= Aeson.object ["effort" .= Aeson.object [Aeson.Key.fromText level .= Aeson.object ["supported" .= True] | level <- levels]]])

-- | The names of the models that the login has.
models :: HTTP.Manager -> Text -> Login.Login -> IO (Either Session.Failure [Text])
models manager baseURL login = fmap (Maybe.mapMaybe (Aeson.Types.parseMaybe (Aeson.withObject "model" (.: "slug")))) <$> listed manager baseURL login

listed :: HTTP.Manager -> Text -> Login.Login -> IO (Either Session.Failure [Aeson.Value])
listed manager baseURL login =
    -- OpenAI leaves out the models that are too new for a Codex of that version.
    calling manager baseURL login (const (pure ())) "/models?client_version=99.0.0" id \response -> do
        body <- HTTP.brConsume response.responseBody
        pure (maybe (Left (Session.Broken "the answer has no models")) Right (Aeson.decode (ByteString.Lazy.fromChunks body) >>= Aeson.Types.parseMaybe (Aeson.withObject "list" (.: "models"))))

-- | Calls the API's endpoint with the login's token, and shows the function the answer's headers.
calling :: HTTP.Manager -> Text -> Login.Login -> (HTTP.ResponseHeaders -> IO ()) -> Text -> (HTTP.Request -> HTTP.Request) -> (HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure a)) -> IO (Either Session.Failure a)
calling manager baseURL login seen path change answered =
    Login.access manager login >>= \case
        Left why -> pure (Left why)
        Right Login.Access{token, accountID} -> do
            request <- change <$> HTTP.parseRequest (Text.unpack (baseURL <> path))
            API.send manager "OpenAI" seen request{HTTP.requestHeaders = [("authorization", "Bearer " <> Text.Encoding.encodeUtf8 token), ("chatgpt-account-id", Text.Encoding.encodeUtf8 accountID), ("originator", "eridu-relayer")] <> request.requestHeaders} answered
