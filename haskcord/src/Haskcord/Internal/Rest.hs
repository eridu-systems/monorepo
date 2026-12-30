-- | Discord's HTTP API (<https://discord.com/developers/docs/reference>), as a bot: where it is, the bot's token, and the requests. The requests wait out Discord's rate limits and give its refusals as values.
module Haskcord.Internal.Rest (
    Account (..),
    account,
    BotToken,
    readBotToken,
    authorization,
    Failure (..),
    Upload (..),
    DiscordRequest (..),
    requestDiscord,
    decodeBody,
    get,
    post,
    requestDecoded,
    requestEmpty,
    requestAt,
    attachmentsField,
) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.IO qualified as Text.IO
import Data.Word qualified as Word
import GHC.Generics qualified as Generics
import Haskcord.Internal.Destination
import Haskcord.Internal.Object
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.MultipartFormData qualified as HTTP.Multipart
import Network.HTTP.Client.TLS qualified as HTTP.TLS
import Network.HTTP.Types qualified as HTTP.Types

-- | A bot's account, by the file that has its token, which is read at each use.
data Account = Account
    { token :: FilePath
    , api :: Text.Text
    -- ^ Discord's API, with its version.
    }
    deriving (Eq, Show, Generics.Generic, Aeson.ToJSON, Aeson.FromJSON)

-- | The account of the token's file. It hears and answers wherever its bot is, and anyone can invite one that is public, so switch "Public Bot" off in Discord's developer portal.
account :: FilePath -> Account
account token = Account{token, api = "https://discord.com/api/v10"}

-- | Never shown, so that no log or REPL output holds it.
newtype BotToken = BotToken Text.Text

-- | The token in the account's file, without the whitespace around it.
readBotToken :: Account -> IO (Either Failure BotToken)
readBotToken config =
    Exception.try @Exception.IOException (Text.IO.readFile config.token) >>= \case
        Left failure -> pure (Left (TokenUnreadable (Text.pack (Exception.displayException failure))))
        Right contents -> pure case Text.strip contents of
            "" -> Left (TokenUnreadable (Text.pack config.token <> " is empty"))
            token -> Right (BotToken token)

-- | The token as a bot's @Authorization@ header and the gateway's @IDENTIFY@ spell it.
authorization :: BotToken -> Text.Text
authorization (BotToken token) = token

-- | Why a request to Discord failed.
data Failure
    = -- | The token's file couldn't be read, or is empty.
      TokenUnreadable Text.Text
    | -- | No response came: the network, or Discord, is down.
      DiscordUnreachable Text.Text
    | -- | Discord answered with an error status, and with its error's code and message if it gave them.
      DiscordRefused {status :: Int, code :: Maybe Int, message :: Maybe Text.Text}
    | -- | Discord answered with what isn't what its documentation promises.
      UnexpectedResponse Text.Text
    | -- | The gateway closed with a code that says that trying again can't help: the token is wrong, or the bot may not have the intents it asks for (<https://discord.com/developers/docs/topics/opcodes-and-status-codes#gateway-gateway-close-event-codes>).
      GatewayRejected {closeCode :: Word.Word16, reason :: Text.Text}
    | -- | The text took several messages and Discord refused after the first ones: those sent, and how many it took.
      PartlySent {sent :: [MessageID], parts :: Int, cause :: Failure}
    | -- | There's no text to send, which Discord can't send.
      EmptyMessage
    | -- | The text takes more than one message, where one is all there can be, as in an edit.
      TooLongForOneMessage {length :: Int}
    | -- | The destination, as written, names no channel or user, or several.
      UnresolvedDestination {written :: Text.Text, unresolved :: Unresolved}
    deriving (Eq, Show)

instance Exception.Exception Failure where
    displayException = \case
        TokenUnreadable reason -> Text.unpack ("the bot's token can't be read: " <> reason)
        DiscordUnreachable reason -> Text.unpack ("Discord can't be reached: " <> reason)
        DiscordRefused{status, code, message} -> "Discord refused the request with status " <> show status <> maybe "" ((": " <>) . Text.unpack) message <> maybe "" (\number -> " (code " <> show number <> ")") code
        UnexpectedResponse reason -> Text.unpack ("Discord answered with what its documentation doesn't promise: " <> reason)
        GatewayRejected{closeCode, reason} -> "Discord's gateway rejected the bot (" <> show closeCode <> ": " <> Text.unpack reason <> ")"
        PartlySent{sent, parts, cause} -> Exception.displayException cause <> " (" <> show (length sent) <> " of " <> show parts <> " messages were sent)"
        EmptyMessage -> "there is no text to send"
        TooLongForOneMessage{length = size} -> "the text takes more than one message (" <> show size <> " characters)"
        UnresolvedDestination{written, unresolved} -> Text.unpack ("\"" <> written <> "\" " <> explained unresolved)

-- | A file sent with a request as an attachment.
data Upload = Upload {filename :: Text.Text, mimeType :: Text.Text, bytes :: ByteString.ByteString}

-- | A request of Discord's API, by the path's segments under the account's 'api'.
data DiscordRequest = DiscordRequest
    { method :: HTTP.Types.Method
    , path :: [Text.Text]
    , query :: [(Text.Text, Text.Text)]
    , body :: Maybe Aeson.Value
    , uploads :: [Upload]
    -- ^ With uploads the request is multipart, as Discord asks of attachments, the body its @payload_json@.
    }

-- | Sends the request as the bot, and gives the body of Discord's success. A request Discord limits, with status 429, is sent again after the time it says to wait, up to 'rateLimitedAttempts' times in all (<https://discord.com/developers/docs/topics/rate-limits>).
requestDiscord :: Account -> DiscordRequest -> IO (Either Failure ByteString.Lazy.ByteString)
requestDiscord config request =
    readBotToken config >>= \case
        Left failure -> pure (Left failure)
        Right token -> requestAt config.api [("Authorization", "Bot " <> Text.Encoding.encodeUtf8 (authorization token))] request

-- | 'requestDiscord' for the API at the base, with the headers. A failure never shows the URL, which may hold a secret (a webhook's does).
requestAt :: Text.Text -> HTTP.Types.RequestHeaders -> DiscordRequest -> IO (Either Failure ByteString.Lazy.ByteString)
requestAt base headers request = attempt rateLimitedAttempts
  where
    attempt attempts =
        Exception.try @HTTP.HttpException (httpRequest base headers request >>= \prepared -> HTTP.TLS.getGlobalManager >>= HTTP.httpLbs prepared) >>= \case
            Left failure -> pure . Left . DiscordUnreachable $ case failure of
                HTTP.HttpExceptionRequest _ why -> Text.pack (show why)
                HTTP.InvalidUrlException _ why -> Text.pack why
            Right response -> case HTTP.Types.statusCode (HTTP.responseStatus response) of
                429
                    | attempts > 1
                    , Just RateLimited{retryAfter} <- Aeson.decode (HTTP.responseBody response) -> do
                        Concurrent.threadDelay (ceiling (retryAfter * 1000000))
                        attempt (attempts - 1)
                status
                    | status >= 200 && status < 300 -> pure (Right (HTTP.responseBody response))
                    | otherwise -> pure (Left (refusal status (HTTP.responseBody response)))

refusal :: Int -> ByteString.Lazy.ByteString -> Failure
refusal status body = DiscordRefused{status, code = field "code", message = field "message"}
  where
    field :: (Aeson.FromJSON value) => Aeson.Key -> Maybe value
    field name = Aeson.decode body >>= Aeson.Types.parseMaybe (Aeson.withObject "error" (Aeson..: name))

rateLimitedAttempts :: Int
rateLimitedAttempts = 5

newtype RateLimited = RateLimited {retryAfter :: Double}

instance Aeson.FromJSON RateLimited where
    parseJSON = Aeson.withObject "rate limit" \object -> RateLimited <$> object Aeson..: "retry_after"

httpRequest :: Text.Text -> HTTP.Types.RequestHeaders -> DiscordRequest -> IO HTTP.Request
httpRequest base headers DiscordRequest{method, path, query, body, uploads} = do
    let encodedPath = ByteString.Lazy.Char8.unpack (Builder.toLazyByteString (HTTP.Types.encodePathSegments path))
    initial <- HTTP.parseRequest (Text.unpack base <> encodedPath)
    let prepared =
            HTTP.setQueryString
                [(Text.Encoding.encodeUtf8 name, Just (Text.Encoding.encodeUtf8 value)) | (name, value) <- query]
                initial
                    { HTTP.method
                    , HTTP.requestHeaders =
                        ("User-Agent", userAgent) : headers <> [("Content-Type", "application/json") | Just _ <- [body]]
                    , -- http-client's failure at a loop of redirects shows their URLs
                      HTTP.redirectCount = 0
                    , HTTP.requestBody = HTTP.RequestBodyLBS (maybe ByteString.Lazy.empty Aeson.encode body)
                    }
    case uploads of
        [] -> pure prepared
        _ -> HTTP.Multipart.formDataBody (payload <> zipWith filePart [0 :: Int ..] uploads) prepared
  where
    payload = [(HTTP.Multipart.partLBS "payload_json" (maybe "{}" Aeson.encode body)){HTTP.Multipart.partContentType = Just "application/json"}]
    filePart number Upload{filename, mimeType, bytes} =
        (HTTP.Multipart.partFileRequestBody ("files[" <> Text.pack (show number) <> "]") (Text.unpack filename) (HTTP.RequestBodyBS bytes)){HTTP.Multipart.partContentType = Just (Text.Encoding.encodeUtf8 mimeType)}

-- | The field of a message's body that names its uploads.
attachmentsField :: [Upload] -> [Aeson.Types.Pair]
attachmentsField uploads = ["attachments" .= [Aeson.object ["id" .= number, "filename" .= filename] | (number, Upload{filename}) <- zip [0 :: Int ..] uploads] | not (null uploads)]

userAgent :: ByteString.ByteString
userAgent = "DiscordBot (https://eridu.systems, 3)"

-- | Discord's success, as the object its documentation promises.
decodeBody :: (Aeson.FromJSON response) => ByteString.Lazy.ByteString -> Either Failure response
decodeBody body = either (Left . UnexpectedResponse . Text.pack) Right (Aeson.eitherDecode body)

-- | A GET request of the path.
get :: [Text.Text] -> DiscordRequest
get path = DiscordRequest{method = HTTP.Types.methodGet, path, query = [], body = Nothing, uploads = []}

-- | A POST request of the path with the body.
post :: [Text.Text] -> Aeson.Value -> DiscordRequest
post path body = DiscordRequest{method = HTTP.Types.methodPost, path, query = [], body = Just body, uploads = []}

-- | Sends the request and decodes the answer.
requestDecoded :: (Aeson.FromJSON response) => Account -> DiscordRequest -> IO (Either Failure response)
requestDecoded config request = (>>= decodeBody) <$> requestDiscord config request

-- | Sends the request that has no answer to decode.
requestEmpty :: Account -> DiscordRequest -> IO (Either Failure ())
requestEmpty config request = (() <$) <$> requestDiscord config request
