-- | The events of a Messages response made of those of a Responses one, as they come. Each item of the output is the block of its index: reasoning a @thinking@ block with the reasoning's summary, whose signature is the item itself, a message a @text@ block and a function call a @tool_use@ block.
--
-- The message starts with its first item, so that a failure before it is still an answer of its own status.
--
-- Meant to be imported qualified, as @Response@.
module Relayer.ChatGPT.Response (
    Response,
    begin,
    heard,
    finished,
    summed,
) where

import Control.Applicative ((<|>))
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.ChatGPT.API qualified as API
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.Session qualified as Session

-- | A response so far: what its events add up to, the model asked, OpenAI's name for the response, and whether its message has started.
data Response = Response {summed :: Event.Reply, model :: Text, identifier :: Text, started :: Bool}

-- | A response of the model that has said nothing yet.
begin :: Text -> Response
begin model = Response{summed = Event.emptyReply, model, identifier = "", started = False}

-- | Whether the response has ended.
finished :: Response -> Bool
finished response = Event.stopped response.summed

-- | What the response's events add up to.
summed :: Response -> Event.Reply
summed response = response.summed

emit :: [Event.Event] -> Response -> (Response, [Event.Event])
emit events response = (response{summed = List.foldl' (flip Event.accumulate) response.summed events}, events)

-- | The response after an event of the API's, and the events it makes. An event that isn't as the API documents it says nothing.
heard :: Aeson.Value -> Response -> Either Session.Failure (Response, [Event.Event])
heard event response = Maybe.fromMaybe (Right (response, [])) (Aeson.Types.parseMaybe (Aeson.withObject "event" \fields -> fields .: "type" >>= said fields) event)
  where
    said :: Aeson.Object -> Text -> Aeson.Types.Parser (Either Session.Failure (Response, [Event.Event]))
    said fields = \case
        "response.created" -> (\identifier -> Right (response{identifier}, [])) <$> (fields .: "response" >>= (.: "id"))
        "response.output_item.added" -> do
            index <- fields .: "output_index"
            block <- fields .: "item" >>= opening
            pure (Right (emit (start <> [Event.blockStart index block]) response{started = True}))
        "response.reasoning_summary_part.added" -> fields .: "summary_index" >>= \part -> if part > (0 :: Int) then more fields "thinking_delta" "thinking" "\n\n" else pure (Right (response, []))
        "response.reasoning_summary_text.delta" -> fields .: "delta" >>= more fields "thinking_delta" "thinking"
        "response.output_text.delta" -> fields .: "delta" >>= more fields "text_delta" "text"
        "response.refusal.delta" -> fields .: "delta" >>= more fields "text_delta" "text"
        "response.function_call_arguments.delta" -> fields .: "delta" >>= more fields "input_json_delta" "partial_json"
        "response.output_item.done" -> do
            index <- fields .: "output_index"
            item <- fields .: "item"
            kind <- item .: "type"
            let signature = Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode item))
            pure (Right (emit ([Event.blockDelta index (typed "signature_delta" ["signature" .= signature]) | kind == ("reasoning" :: Text)] <> [Event.blockStop index]) response))
        "response.completed" -> ending fields (if null [() | Messages.ToolUseBlock{} <- Event.replyContent response.summed] then "end_turn" else "tool_use")
        "response.incomplete" -> do
            reason <- fields .: "response" >>= (.: "incomplete_details") >>= (.: "reason")
            ending fields (if reason == ("max_output_tokens" :: Text) then "max_tokens" else "refusal")
        "response.failed" -> Left . API.failureOf <$> (fields .: "response" >>= (.: "error"))
        "error" -> Left . API.failureOf <$> (fields .: "error" <|> pure event)
        _ -> pure (Right (response, []))
    start = [Event.messageStart response.model response.identifier | not response.started]
    more fields kind field text = (\index -> Right (emit [Event.blockDelta index (typed kind [field .= (text :: Text)])] response)) <$> fields .: "output_index"
    ending fields reason = do
        usage <- fields .: "response" >>= (.: "usage") >>= usageOf
        pure (Right (emit (start <> Event.messageEnd reason usage) response{started = True}))

opening :: Aeson.Value -> Aeson.Types.Parser Aeson.Value
opening = Aeson.withObject "item" \item ->
    item .: "type" >>= \case
        "reasoning" -> pure (typed "thinking" ["thinking" .= ("" :: Text), "signature" .= ("" :: Text)])
        "message" -> pure (typed "text" ["text" .= ("" :: Text)])
        "function_call" -> do
            callID <- item .: "call_id"
            name <- item .: "name"
            pure (typed "tool_use" ["id" .= (callID :: Text), "name" .= (name :: Text), "input" .= Aeson.object []])
        other -> fail ("an item of type " <> Text.unpack other)

-- | The usage as the Messages API counts it, the input apart from what the cache read and wrote.
usageOf :: Aeson.Object -> Aeson.Types.Parser Aeson.Value
usageOf usage = do
    input <- usage .: "input_tokens"
    output <- usage .: "output_tokens"
    details <- usage .:? "input_tokens_details" .!= mempty
    cached <- details .:? "cached_tokens" .!= 0
    written <- details .:? "cache_write_tokens" .!= 0
    pure (Aeson.object ["input_tokens" .= (input - cached - written :: Int), "cache_read_input_tokens" .= cached, "cache_creation_input_tokens" .= written, "output_tokens" .= (output :: Int)])

typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
typed kind fields = Aeson.object (("type" .= kind) : fields)
