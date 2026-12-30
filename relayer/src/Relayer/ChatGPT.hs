-- | OpenAI's models on the plan of a ChatGPT login ("Relayer.ChatGPT.Login"), by the Responses API: no CLI runs and no session is held, as each request has the whole conversation.
--
-- Meant to be imported qualified, as @ChatGPT@.
module Relayer.ChatGPT (
    respond,
    model,
    models,
) where

import Codec.Compression.Zstd qualified as Zstd
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.UUID qualified as UUID
import Network.HTTP.Client qualified as HTTP
import Relayer.OpenAI.API qualified as API
import Relayer.ChatGPT.Login qualified as Login
import Relayer.OpenAI.Responses.Request qualified as Request
import Relayer.OpenAI.Responses.Response qualified as Response
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.Prefix qualified as Prefix
import Relayer.Session qualified as Session

-- | Answers the request from the API at the base URL, passing on the model's events as they come. An event may have been passed on before a failure.
respond :: HTTP.Manager -> Text -> Login.Login -> Messages.Request -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
respond manager baseURL login request emit =
    calling manager baseURL login "/responses" asked (API.listen emit (Response.begin request.model))
  where
    asked initial =
        initial
            { HTTP.method = "POST"
            , -- Requests of one session-id share a prompt cache; without it, each has its own.
              HTTP.requestHeaders = [("content-type", "application/json"), ("content-encoding", "zstd"), ("accept", "text/event-stream")] <> foldMap (\session -> [("session-id", UUID.toASCIIBytes session)]) (Prefix.conversation request)
            , -- With this login, OpenAI refuses a body of more than about 1 MB that isn't compressed.
              HTTP.requestBody = HTTP.RequestBodyBS (Zstd.compress 3 (ByteString.Lazy.toStrict (Aeson.encode (Request.body request))))
            }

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
    calling manager baseURL login "/models" id \response -> do
        body <- HTTP.brConsume response.responseBody
        pure (maybe (Left (Session.Broken "the answer has no models")) Right (Aeson.decode (ByteString.Lazy.fromChunks body) >>= Aeson.Types.parseMaybe (Aeson.withObject "list" (.: "models"))))

-- | Calls the API's endpoint with the login's token.
calling :: HTTP.Manager -> Text -> Login.Login -> Text -> (HTTP.Request -> HTTP.Request) -> (HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure a)) -> IO (Either Session.Failure a)
calling manager baseURL login path change answered =
    Login.token manager login >>= \case
        Left why -> pure (Left why)
        Right token -> do
            request <- change <$> HTTP.parseRequest (Text.unpack (baseURL <> path))
            API.send manager "OpenAI" request{HTTP.requestHeaders = ("authorization", "Bearer " <> Text.Encoding.encodeUtf8 token) : request.requestHeaders} answered
