-- | OpenAI's models on the plan of a ChatGPT login ("Relayer.ChatGPT.Login"), by the Responses API: no CLI runs and no session is held, as each request has the whole conversation.
--
-- Meant to be imported qualified, as @ChatGPT@.
module Relayer.ChatGPT (
    respond,
    model,
) where

import Codec.Compression.Zstd qualified as Zstd
import Control.Monad qualified as Monad
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable qualified as Foldable
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.UUID qualified as UUID
import Network.HTTP.Client qualified as HTTP
import Relayer.ChatGPT.API qualified as API
import Relayer.ChatGPT.Login qualified as Login
import Relayer.ChatGPT.Request qualified as Request
import Relayer.ChatGPT.Response qualified as Response
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.Prefix qualified as Prefix
import Relayer.Session qualified as Session

-- | Answers the request from the API at the base URL, passing on the model's events as they come. An event may have been passed on before a failure.
respond :: HTTP.Manager -> Text -> Login.Login -> Messages.Request -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
respond manager baseURL login request emit =
    calling manager baseURL login "/responses" asked \response -> reading response.responseBody "" (Response.begin request.model)
  where
    asked initial =
        initial
            { HTTP.method = "POST"
            , -- Requests of one session-id share a prompt cache; without it, each has its own.
              HTTP.requestHeaders = [("content-type", "application/json"), ("content-encoding", "zstd"), ("accept", "text/event-stream")] <> foldMap (\session -> [("session-id", UUID.toASCIIBytes session)]) conversation
            , -- With this login, OpenAI refuses a body of more than about 1 MB that isn't compressed.
              HTTP.requestBody = HTTP.RequestBodyBS (Zstd.compress 3 (ByteString.Lazy.toStrict (Aeson.encode (Request.body request))))
            }
    -- What a conversation keeps as it grows: how it was launched, and its first message.
    conversation = case Prefix.prefixes request of
        _ : first : _ -> UUID.fromByteString (ByteString.Lazy.fromStrict (ByteString.take 16 first.bytes))
        _ -> Nothing
    reading source rest response
        | Response.finished response = pure (Right (Session.outcomeOf (Response.summed response)))
        | otherwise = do
            chunk <- HTTP.brRead source
            if ByteString.null chunk
                then pure (Left (Session.Broken "OpenAI's answer stopped before its end"))
                else do
                    let (whole, unfinished) = ByteString.Char8.spanEnd (/= '\n') (rest <> chunk)
                    hearing [event | line <- ByteString.Char8.lines whole, Just json <- [ByteString.stripPrefix "data:" line], Just event <- [Aeson.decodeStrict json]] response >>= either (pure . Left) (reading source unfinished)
    hearing events response = case events of
        [] -> pure (Right response)
        event : later -> case Response.heard event response of
            Left why -> pure (Left why)
            Right (after, made) -> mapM_ emit made >> hearing later after

-- | What OpenAI says of a model for this login, as the Messages API's @GET /v1/models/ID@ says it: the context window that the plan has unless asked for a longer one, which costs more, and the efforts.
model :: HTTP.Manager -> Text -> Login.Login -> Text -> IO (Either Session.Failure Aeson.Value)
model manager baseURL login name =
    calling manager baseURL login "/models" id \response -> do
        listed <- HTTP.brConsume response.responseBody
        pure (maybe (Left missing) Right (Aeson.decode (ByteString.Lazy.fromChunks listed) >>= Aeson.Types.parseMaybe found))
  where
    missing = Session.Rejected{status = 404, kind = Session.kindOfStatus 404, message = "the plan has no model " <> name}
    found = Aeson.withObject "list" \list -> list .: "models" >>= Foldable.asum . map described
    described entry = do
        slug <- entry .: "slug"
        Monad.guard (slug == name)
        window <- entry .: "context_window"
        levels <- entry .: "supported_reasoning_levels" >>= traverse (.: "effort")
        pure (Aeson.object ["type" .= ("model" :: Text), "id" .= slug, "max_input_tokens" .= (window :: Int), "capabilities" .= Aeson.object ["effort" .= Aeson.object [Aeson.Key.fromText level .= Aeson.object ["supported" .= True] | level <- levels]]])

-- | Calls the API's endpoint with the login's token.
calling :: HTTP.Manager -> Text -> Login.Login -> Text -> (HTTP.Request -> HTTP.Request) -> (HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure a)) -> IO (Either Session.Failure a)
calling manager baseURL login path change answered =
    Login.token manager login >>= \case
        Left why -> pure (Left why)
        Right token -> do
            request <- change <$> HTTP.parseRequest (Text.unpack (baseURL <> path))
            API.send manager request{HTTP.requestHeaders = ("authorization", "Bearer " <> Text.Encoding.encodeUtf8 token) : request.requestHeaders} answered
