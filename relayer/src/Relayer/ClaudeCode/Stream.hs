-- | Claude Code's stream-json, as @claude -p --input-format stream-json --output-format stream-json --verbose --include-partial-messages@ speaks it: a JSON object per line each way. relayer reads of it what it needs to answer: the session's name, the events of the API's stream (which Claude Code writes as @stream_event@ with @--include-partial-messages@, the API's own), and how a turn ended.
--
-- Meant to be imported qualified, as @Stream@.
module Relayer.ClaudeCode.Stream (
    mcpServerName,
    qualifiedName,
    Output (..),
    readOutputLine,
    userContent,
    encodeUserMessage,
) where

import Control.Monad ((>=>))
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Aeson.Encoding
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Char qualified as Char
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.RateLimits qualified as RateLimits
import Relayer.Session qualified as Session

-- | The name that Claude Code knows relayer's tool shim by.
mcpServerName :: Text
mcpServerName = "relayer"

toolPrefix :: Text
toolPrefix = "mcp__" <> mcpServerName <> "__"

-- | A tool as Claude Code names it.
qualifiedName :: Text -> Text
qualifiedName = (toolPrefix <>)

-- | A line of Claude Code's output, as far as relayer reads it.
data Output
    = -- | A turn starts in the session of that id.
      Initialised Text
    | -- | An event of the model's stream, of the session's own model, with the tool names as the client declared them.
      Streamed Event.Event
    | -- | The turn is over, and failed for this reason if it did.
      Finished (Maybe Text)
    | -- | The CLI gave up on the model's API: the HTTP status and the error's type and message, as the API would have answered.
      Rejected Int Text Text
    | -- | The CLI's request failed and it tries again, as far as it says.
      Retrying Text
    | -- | The subscription's usage windows, as the CLI last had them.
      RateLimited RateLimits.Windows
    | Ignored
    deriving (Eq, Show)

-- | Reads a line, or says why it isn't one Claude Code writes.
readOutputLine :: ByteString.ByteString -> Either Text Output
readOutputLine line = either (Left . Text.pack) Right do
    value <- Aeson.eitherDecodeStrict line
    Aeson.Types.parseEither (Aeson.withObject "message" output) value

output :: Aeson.Object -> Aeson.Types.Parser Output
output object = do
    messageType <- object .: "type"
    subtype <- object .:? "subtype"
    case (messageType :: Text, subtype :: Maybe Text) of
        ("system", Just "init") -> Initialised <$> object .: "session_id"
        ("stream_event", _) -> do
            topLevel <- (== Aeson.Null) <$> object .:? "parent_tool_use_id" .!= Aeson.Null
            event <- object .: "event"
            kind <- event .: "type"
            pure if topLevel then Streamed Event.Event{name = kind, body = unqualified (Aeson.Object event)} else Ignored
        ("assistant", _) -> do
            topLevel <- (== Aeson.Null) <$> object .:? "parent_tool_use_id" .!= Aeson.Null
            message <- object .: "message"
            model <- message .:? "model"
            category <- object .:? "error"
            flagged <- object .:? "isApiErrorMessage" .!= False
            blocks <- message .:? "content" .!= []
            stopReason <- message .:? "stop_reason"
            let said = Text.intercalate "\n" [words' | block <- blocks :: [Aeson.Object], Just (Aeson.String words') <- [Aeson.KeyMap.lookup "text" block]]
            pure
                if topLevel && model == Just ("<synthetic>" :: Text) && (flagged || Maybe.isJust (category :: Maybe Text)) && stopReason /= Just ("refusal" :: Text)
                    then let (status, kind, text) = rejection category said in Rejected status kind text
                    else Ignored
        ("system", Just "api_retry") -> do
            attempt <- object .:? "attempt" .!= (0 :: Int)
            maxRetries <- object .:? "max_retries" .!= (0 :: Int)
            delay <- object .:? "retry_delay_ms" .!= (0 :: Double)
            status <- object .:? "error_status"
            category <- object .:? "error"
            pure . Retrying $
                "Claude Code retries its request, attempt " <> Text.pack (show attempt) <> " of " <> Text.pack (show maxRetries) <> " in " <> Text.pack (show (round delay :: Int)) <> " ms, after " <> Text.intercalate " " (maybe [] (\code -> ["status " <> Text.pack (show (code :: Int))]) status <> Maybe.maybeToList category)
        ("rate_limit_event", _) -> RateLimited <$> (object .: "rate_limit_info" >>= RateLimits.parse)
        ("result", _) -> do
            isError <- object .:? "is_error" .!= False
            reason <- object .:? "result"
            errors <- object .:? "errors" .!= []
            pure . Finished $
                if isError || not (null (errors :: [Text]))
                    then Just (Maybe.fromMaybe (Text.intercalate "\n" errors) reason)
                    else Nothing
        _ -> pure Ignored

rejection :: Maybe Text -> Text -> (Int, Text, Text)
rejection category said = case Text.stripPrefix "API Error: " said of
    Just rest
        | (digits, body) <- Text.span Char.isDigit rest
        , not (Text.null digits) ->
            let status = read (Text.unpack digits)
             in case Aeson.decodeStrict (Text.Encoding.encodeUtf8 (Text.strip body)) >>= Aeson.Types.parseMaybe (Aeson.withObject "error body" (.: "error") >=> Aeson.withObject "error" \error' -> (,) <$> error' .: "type" <*> error' .: "message") of
                    Just (kind, message) -> (status, kind, message)
                    Nothing -> (status, Session.kindOfStatus status, said)
    _
        | "prompt is too long" `Text.isPrefixOf` Text.toLower said -> (400, "invalid_request_error", said)
        | "overloaded" `Text.isInfixOf` Text.toLower said -> (529, "overloaded_error", said)
        | otherwise -> case category of
            Just "invalid_request" -> (400, "invalid_request_error", said)
            Just "authentication_failed" -> (401, "authentication_error", said)
            Just "billing_error" -> (402, "billing_error", said)
            Just "rate_limit" -> (429, "rate_limit_error", said)
            Just "server_error" -> (500, "api_error", said)
            _ -> (502, "api_error", said)

unqualified :: Aeson.Value -> Aeson.Value
unqualified = \case
    Aeson.Object event
        | Aeson.KeyMap.lookup "type" event == Just "content_block_start"
        , Just (Aeson.Object block) <- Aeson.KeyMap.lookup "content_block" event
        , Just (Aeson.String name) <- Aeson.KeyMap.lookup "name" block ->
            Aeson.Object (Aeson.KeyMap.insert "content_block" (Aeson.Object (Aeson.KeyMap.insert "name" (Aeson.String (Maybe.fromMaybe name (Text.stripPrefix toolPrefix name))) block)) event)
    other -> other

-- | The content of a user message as Claude Code holds it: text alone is a string, and anything else the blocks, those that it makes itself (a tool's result, an image) with their fields in the order it makes them. It sends the message to the model as it holds it, so a history written down for it to resume has to be in that form, field by field, or the model's request has another one.
userContent :: [Messages.Block] -> Aeson.Encoding
userContent = \case
    [Messages.TextBlock text] -> Aeson.toEncoding text
    blocks -> Aeson.Encoding.list blockEncoding blocks

blockEncoding :: Messages.Block -> Aeson.Encoding
blockEncoding = \case
    Messages.ToolResultBlock{callID, output = results, status}
        | status == Messages.Failed -> Aeson.Encoding.pairs ("type" .= ("tool_result" :: Text) <> "content" .= Text.intercalate "\n" [text | Messages.TextBlock text <- results] <> "is_error" .= True <> "tool_use_id" .= callID)
        | otherwise -> Aeson.Encoding.pairs ("tool_use_id" .= callID <> "type" .= ("tool_result" :: Text) <> Aeson.Encoding.pair "content" (Aeson.Encoding.list resultContentEncoding results) <> foldMap ("status" .=) ["running" :: Text | status == Messages.Running])
    other -> resultContentEncoding other

resultContentEncoding :: Messages.Block -> Aeson.Encoding
resultContentEncoding = \case
    Messages.TextBlock text -> Aeson.Encoding.pairs ("type" .= ("text" :: Text) <> "text" .= text)
    Messages.ImageBlock (Aeson.Object source)
        | Just kind <- Aeson.KeyMap.lookup "type" source
        , Just mediaType <- Aeson.KeyMap.lookup "media_type" source
        , Just bytes <- Aeson.KeyMap.lookup "data" source ->
            Aeson.Encoding.pairs ("type" .= ("image" :: Text) <> Aeson.Encoding.pair "source" (Aeson.Encoding.pairs ("type" .= kind <> "media_type" .= mediaType <> "data" .= bytes)))
    other -> Aeson.toEncoding (Messages.blockValue other)

-- | A message to the model, which Claude Code delivers as written: it doesn't expand @\@path@ mentions in it or run it as a command when it starts with @/@.
encodeUserMessage :: [Messages.Block] -> ByteString.ByteString
encodeUserMessage blocks =
    ByteString.Lazy.toStrict . Aeson.Encoding.encodingToLazyByteString . Aeson.Encoding.pairs $
        "type" .= ("user" :: Text)
            <> Aeson.Encoding.pair "message" (Aeson.Encoding.pairs ("role" .= ("user" :: Text) <> Aeson.Encoding.pair "content" (userContent blocks)))
            <> "parent_tool_use_id" .= Aeson.Null
            <> "client_composed" .= True
