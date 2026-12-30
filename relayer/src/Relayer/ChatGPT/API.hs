-- | Requests to OpenAI, under relayer's own name, and why one failed.
--
-- Meant to be imported qualified, as @API@.
module Relayer.ChatGPT.API (
    send,
    failureOf,
) where

import Control.Applicative ((<|>))
import Control.Exception qualified as Exception
import Data.Aeson ((.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version qualified as Version
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Paths_relayer qualified
import Relayer.Session qualified as Session

-- | Sends the request and reads an answer that succeeded.
send :: HTTP.Manager -> HTTP.Request -> (HTTP.Response HTTP.BodyReader -> IO (Either Session.Failure a)) -> IO (Either Session.Failure a)
send manager request answered =
    Exception.try (HTTP.withResponse request{HTTP.requestHeaders = ("user-agent", userAgent) : request.requestHeaders} manager received) >>= \case
        Right result -> pure result
        Left (HTTP.HttpExceptionRequest _ why) -> pure (Left (Session.Broken ("OpenAI can't be reached: " <> Text.pack (show why))))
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

rejected :: Int -> Text -> Session.Failure
rejected status message = Session.Rejected{status, kind = Session.kindOfStatus status, message = "OpenAI: " <> message}

errorOf :: Aeson.Value -> Aeson.Types.Parser (Maybe Text, Text)
errorOf = Aeson.withObject "error" \object -> do
    code <- object .:? "code"
    message <- object .: "message"
    pure (code, maybe message (<> ": " <> message) code)

-- | The failure that an error object of a stream tells, with the status that the API answers it with when no stream has begun.
failureOf :: Aeson.Value -> Session.Failure
failureOf value = case Aeson.Types.parseMaybe errorOf value of
    Nothing -> Session.Broken ("OpenAI failed: " <> Text.pack (ByteString.Char8.unpack (ByteString.Lazy.toStrict (Aeson.encode value))))
    Just (code, message) -> maybe (Session.Broken message) (`rejected` message) (code >>= status)
  where
    status code
        | code `elem` ["context_length_exceeded", "invalid_prompt", "subscription_sharing_unsupported_capability"] = Just 400
        | "limit_exceeded" `Text.isSuffixOf` code = Just 429
        | code == "subscription_sharing_user_not_eligible" = Just 403
        | otherwise = Nothing
