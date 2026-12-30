-- | Requests to OpenAI's API, or to one like it, under relayer's own name, and what its answers have in common.
--
-- Meant to be imported qualified, as @API@.
module Relayer.OpenAI.API (
    send,
    Stream (..),
    listen,
    failureOf,
    usageOf,
    formatOf,
    typed,
) where

import Control.Applicative ((<|>))
import Control.Exception qualified as Exception
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Version qualified as Version
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Paths_relayer qualified
import Relayer.Messages.Event qualified as Event
import Relayer.SSE qualified as SSE
import Relayer.Session qualified as Session

-- | Sends the request to the API of that name and reads an answer that succeeded.
send :: HTTP.Manager -> Text -> HTTP.Request -> (HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure a)) -> IO (Either Session.Failure a)
send manager name request answered =
    Exception.try (HTTP.withResponse request{HTTP.requestHeaders = ("user-agent", userAgent) : request.requestHeaders} manager received) >>= \case
        Right result -> pure (Bifunctor.first named result)
        Left (HTTP.HttpExceptionRequest _ why) -> pure (Left (Session.Broken (name <> " can't be reached: " <> Text.pack (show why))))
        Left (HTTP.InvalidUrlException _ why) -> pure (Left (Session.Broken (Text.pack why)))
  where
    userAgent = "relayer/" <> ByteString.Char8.pack (Version.showVersion Paths_relayer.version)
    received response
        | HTTP.statusIsSuccessful response.responseStatus = answered response
        | otherwise = do
            body <- HTTP.brReadSome response.responseBody 10000
            let status = HTTP.statusCode response.responseStatus
            pure (Left (rejected status (Maybe.fromMaybe (Text.pack (show status)) (Aeson.decode body >>= Aeson.Types.parseMaybe said))))
    said = Aeson.withObject "answer" \answer -> (answer .: "error" >>= \why -> Aeson.parseJSON why <|> (snd <$> errorOf why)) <|> answer .: "detail"
    named = \case
        Session.Broken why -> Session.Broken (name <> ": " <> why)
        Session.Rejected{status, kind, message} -> Session.Rejected{status, kind, message = name <> ": " <> message}

-- | An answer that is being streamed: what its events add up to, and what follows from the next one, or from there being no more.
data Stream = Stream
    { summed :: Event.Reply
    , heard :: Aeson.Value -> Either Session.Failure (Stream, [Event.Event])
    , ended :: Either Session.Failure (Stream, [Event.Event])
    }

-- | Hears the response to its end, passing on the events it makes.
listen :: (Event.Event -> IO ()) -> Stream -> HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure Session.Outcome)
listen emit began response = reading "" began
  where
    reading rest stream
        | Event.stopped stream.summed = pure (Right (Session.outcomeOf stream.summed))
        | otherwise = do
            chunk <- HTTP.brRead response.responseBody
            if ByteString.null chunk
                then passing stream.ended (pure . Right . Session.outcomeOf . (.summed))
                else let (events, unfinished) = SSE.heard (rest <> chunk) in hearing unfinished events stream
    hearing unfinished events stream = case events of
        [] -> reading unfinished stream
        event : later -> passing (stream.heard event) (hearing unfinished later)
    passing step continue = case step of
        Left why -> pure (Left why)
        Right (after, made) -> mapM_ emit made >> continue after

rejected :: Int -> Text -> Session.Failure
rejected status message = Session.Rejected{status, kind = Session.kindOfStatus status, message}

errorOf :: Aeson.Value -> Aeson.Types.Parser (Maybe Text, Text)
errorOf = Aeson.withObject "error" \object -> do
    -- OpenRouter's codes are numbers.
    code <- object .:? "code" >>= traverse \value -> Aeson.parseJSON value <|> (Text.pack . show <$> (Aeson.parseJSON value :: Aeson.Types.Parser Int))
    message <- object .: "message"
    pure (code, maybe message (<> ": " <> message) code)

-- | The failure that an error object of a stream tells, with the status that the API answers it with when no stream has begun.
failureOf :: Aeson.Value -> Session.Failure
failureOf value = case Aeson.Types.parseMaybe errorOf value of
    Nothing -> Session.Broken (Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode value)))
    Just (code, message) -> maybe (Session.Broken message) (`rejected` message) (code >>= status)
  where
    status code
        | code `elem` ["context_length_exceeded", "invalid_prompt", "subscription_sharing_unsupported_capability"] = Just 400
        | "limit_exceeded" `Text.isSuffixOf` code = Just 429
        | code == "subscription_sharing_user_not_eligible" = Just 403
        | code `elem` ["401", "402", "403", "429"] = Just (read (Text.unpack code))
        | otherwise = Nothing

-- | The usage of either of OpenAI's APIs as the Messages API counts it, the input apart from what the cache read and wrote, with OpenRouter's @cost@ in dollars.
usageOf :: Aeson.Object -> Aeson.Types.Parser Aeson.Value
usageOf usage = do
    input <- usage .: "input_tokens" <|> usage .: "prompt_tokens"
    output <- usage .: "output_tokens" <|> usage .: "completion_tokens"
    details <- (usage .: "input_tokens_details" <|> usage .: "prompt_tokens_details") <|> pure mempty
    cached <- details .:? "cached_tokens" .!= 0
    written <- details .:? "cache_write_tokens" .!= 0
    cost <- usage .:? "cost"
    pure (Aeson.object (["input_tokens" .= (input - cached - written :: Int), "cache_read_input_tokens" .= cached, "cache_creation_input_tokens" .= written, "output_tokens" .= (output :: Int)] <> ["cost" .= (dollars :: Scientific) | Just dollars <- [cost]]))

-- | The Messages API's format of an answer as OpenAI's APIs have it, given how the fields of a schema are held there. A schema that allows no other fields is kept to strictly.
formatOf :: ([Aeson.Types.Pair] -> Aeson.Value) -> Aeson.Value -> Aeson.Value
formatOf held format = Maybe.fromMaybe format (Aeson.Types.parseMaybe (Aeson.withObject "format" \fields -> fields .: "schema") format >>= Just . schema)
  where
    schema object = held ["name" .= ("answer" :: Text), "schema" .= (object :: Aeson.Object), "strict" .= (Aeson.KeyMap.lookup "additionalProperties" object == Just (Aeson.Bool False))]

-- | An object with that @type@.
typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
typed kind fields = Aeson.object (("type" .= kind) : fields)
