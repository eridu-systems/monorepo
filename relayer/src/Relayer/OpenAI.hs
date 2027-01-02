-- | An API that speaks as OpenAI's do, asked with a key: OpenAI itself, OpenRouter, a llama.cpp.
--
-- Meant to be imported qualified, as @OpenAI@.
module Relayer.OpenAI (
    Endpoint (..),
    responses,
    chatCompletions,
    models,
    refusesReasoning,
    withoutReasoning,
) where

import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable qualified as Foldable
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Network.HTTP.Client qualified as HTTP
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.OpenAI.API qualified as API
import Relayer.OpenAI.ChatCompletions.Request qualified as ChatCompletions.Request
import Relayer.OpenAI.ChatCompletions.Response qualified as ChatCompletions.Response
import Relayer.OpenAI.Responses.Request qualified as Responses.Request
import Relayer.OpenAI.Responses.Response qualified as Responses.Response
import Relayer.Session qualified as Session

-- | Where an API is, up to its paths, and the key for it.
data Endpoint = Endpoint {baseURL :: Text, key :: Maybe ByteString}

-- | Answers the request by the Responses API, passing on the model's events as they come. An event may have been passed on before a failure.
responses :: HTTP.Manager -> Endpoint -> Messages.Request -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
responses manager endpoint request emit =
    asking body >>= \case
        Left Session.Rejected{message} | refusesReasoning (Text.Encoding.encodeUtf8 message) -> asking (withoutReasoning body)
        answered -> pure answered
  where
    body = Responses.Request.keyBody request
    asking asked = calling manager endpoint "/responses" (posting asked) (API.listen emit (Responses.Response.begin request.model))

-- | As 'responses', by the Chat Completions API.
chatCompletions :: HTTP.Manager -> Endpoint -> Messages.Request -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
chatCompletions manager endpoint request emit =
    calling manager endpoint "/chat/completions" (posting (ChatCompletions.Request.body request)) (API.listen emit (ChatCompletions.Response.begin request.model))

posting :: Aeson.Value -> HTTP.Request -> HTTP.Request
posting body request = request{HTTP.method = "POST", HTTP.requestHeaders = ("content-type", "application/json") : request.requestHeaders, HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode body)}

-- | The names of the models that the API has.
models :: HTTP.Manager -> Endpoint -> IO (Either Session.Failure (Set.Set Text))
models manager endpoint =
    calling manager endpoint "/models" (\request -> request{HTTP.responseTimeout = HTTP.responseTimeoutMicro 5_000_000}) \response -> do
        listed <- HTTP.brConsume response.responseBody
        pure (maybe (Left (Session.Broken "the answer has no models")) Right (Aeson.decode (ByteString.Lazy.fromChunks listed) >>= Aeson.Types.parseMaybe names))
  where
    names = Aeson.withObject "list" \list -> list .: "data" >>= fmap Set.fromList . traverse (.: "id")

calling :: HTTP.Manager -> Endpoint -> Text -> (HTTP.Request -> HTTP.Request) -> (HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure a)) -> IO (Either Session.Failure a)
calling manager endpoint path change answered = case HTTP.parseRequest (Text.unpack (endpoint.baseURL <> path)) of
    Nothing -> pure (Left (Session.Broken ("not a URL: " <> endpoint.baseURL)))
    Just request -> API.send manager endpoint.baseURL (const (pure ())) (change request{HTTP.requestHeaders = [("authorization", "Bearer " <> key) | Just key <- [endpoint.key]]}) answered

-- | Whether an error says that the request has the encrypted reasoning of another organisation, as when a conversation comes from another account.
refusesReasoning :: ByteString -> Bool
refusesReasoning = ("invalid_encrypted_content" `ByteString.isInfixOf`)

-- | A request of the Responses API without the reasoning in its history.
withoutReasoning :: Aeson.Value -> Aeson.Value
withoutReasoning = \case
    Aeson.Object body | Just (Aeson.Array input) <- Aeson.KeyMap.lookup "input" body -> Aeson.Object (Aeson.KeyMap.insert "input" (Aeson.toJSON (filter (not . isReasoning) (Foldable.toList input))) body)
    body -> body
  where
    isReasoning = \case
        Aeson.Object item -> Aeson.KeyMap.lookup "type" item == Just "reasoning"
        _ -> False
