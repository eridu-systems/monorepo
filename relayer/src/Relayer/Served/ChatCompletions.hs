-- | OpenAI's Chat Completions API, as programs speak it: @POST /v1/chat/completions@.
--
-- Meant to be imported qualified, as @ChatCompletions@.
module Relayer.Served.ChatCompletions (
    served,
) where

import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages
import Relayer.OpenAI.API (typed)
import Relayer.SSE qualified as SSE
import Relayer.Served (Scribe (..), Served (..), Turn (..))
import Relayer.Served qualified as Served

-- | The request, which came at that time (seconds since the epoch).
served :: Int -> Aeson.Object -> Aeson.Types.Parser Served
served created body = do
    model <- body .: "model"
    several <- body .:? "n" .!= (1 :: Int)
    Monad.unless (several == 1) (fail "n has to be 1")
    turns <- body .: "messages" >>= traverse turn
    (system, messages) <- Served.conversationOf turns
    tools <- body .:? "tools" .!= [] >>= fmap Maybe.catMaybes . traverse tool
    (thinking, effort) <- body .:? "reasoning_effort" >>= Served.effortOf
    maxTokens <- (<|>) <$> body .:? "max_completion_tokens" <*> body .:? "max_tokens"
    stream <- body .:? "stream" .!= False
    temperature <- body .:? "temperature"
    topP <- body .:? "top_p"
    stopSequences <- body .:? "stop" >>= maybe (pure []) (\stop -> Aeson.parseJSON stop <|> (: []) <$> Aeson.parseJSON stop)
    toolChoice <- body .:? "tool_choice" >>= traverse choice
    oneCall <- maybe False not <$> body .:? "parallel_tool_calls"
    format <- body .:? "response_format" .!= mempty >>= formatOf
    counted <- body .:? "stream_options" .!= mempty >>= \options -> options .:? "include_usage" .!= False
    pure
        Served
            { asked = Messages.Request{wait = Nothing, display = Messages.Summarized, ..}
            , whole = completion created
            , streamed = chunks counted Chunk{identifier = "", model, created, calls = 0, silent = False, usage = mempty}
            }

turn :: Aeson.Object -> Aeson.Types.Parser Turn
turn message = do
    role <- message .: "role"
    content <- message .:? "content" .!= Aeson.Null >>= Served.textual part
    case role :: Text of
        "system" -> pure (System (textOf content))
        "developer" -> pure (System (textOf content))
        "user" -> pure (Said Messages.User content)
        "assistant" -> Said Messages.Assistant . (content <>) <$> (message .:? "tool_calls" .!= [] >>= traverse call)
        "tool" -> (\callID -> Said Messages.User [Messages.ToolResultBlock{callID, output = content, status = Messages.Completed}]) <$> message .: "tool_call_id"
        other -> fail ("unknown role " <> Text.unpack other)
  where
    textOf content = Text.concat [text | Messages.TextBlock text <- content]
    call fields = do
        function <- fields .: "function"
        Messages.ToolUseBlock <$> fields .: "id" <*> function .: "name" <*> (Served.argumentsOf <$> function .:? "arguments" .!= "")

part :: Aeson.Object -> Aeson.Types.Parser Messages.Block
part fields =
    fields .: "type" >>= \case
        "text" -> Messages.TextBlock <$> fields .: "text"
        "refusal" -> Messages.TextBlock <$> fields .: "refusal"
        "image_url" -> Served.pictureOf <$> (fields .: "image_url" >>= (.: "url"))
        "input_audio" -> fields .: "input_audio" >>= \audio -> (\format base64 -> Messages.FileBlock{mediaType = "audio/" <> format, base64, detailed = False}) <$> audio .: "format" <*> audio .: "data"
        "file" -> fields .: "file" >>= (.: "file_data") >>= Served.fileOf
        other -> fail ("unsupported content part " <> Text.unpack other)

-- | A function; the tools that OpenAI runs itself are left out.
tool :: Aeson.Object -> Aeson.Types.Parser (Maybe Messages.Tool)
tool declared =
    declared .:? "function" >>= traverse \function ->
        Messages.Tool <$> function .: "name" <*> function .:? "description" .!= "" <*> function .:? "parameters" .!= typed "object" []

choice :: Aeson.Value -> Aeson.Types.Parser Messages.ToolChoice
choice = \case
    Aeson.String "none" -> pure Messages.NoTool
    Aeson.String "required" -> pure Messages.AnyTool
    Aeson.Object chosen -> (Messages.NamedTool <$> (chosen .: "function" >>= (.: "name"))) <|> pure Messages.AutoTool
    _ -> pure Messages.AutoTool

formatOf :: Aeson.Object -> Aeson.Types.Parser (Maybe Aeson.Value)
formatOf format =
    format .:? "type" .!= "text" >>= \case
        "json_schema" -> (\schema -> Just (typed "json_schema" ["schema" .= (schema :: Aeson.Value)])) <$> (format .: "json_schema" >>= (.: "schema"))
        "json_object" -> pure (Just (Aeson.Object format))
        other -> if other == ("text" :: Text) then pure Nothing else fail ("unknown response format " <> Text.unpack other)

finishOf :: Text -> Text
finishOf = \case
    "tool_use" -> "tool_calls"
    "max_tokens" -> "length"
    "model_context_window_exceeded" -> "length"
    "refusal" -> "content_filter"
    _ -> "stop"

usageOf :: Aeson.Value -> Aeson.Value
usageOf = Served.usageAs "prompt_tokens" "completion_tokens"

named :: Text -> Text
named = ("chatcmpl-" <>)

-- | A message as a completion.
completion :: Int -> Aeson.Value -> Aeson.Value
completion created message = Maybe.fromMaybe message (Aeson.Types.parseMaybe (Aeson.withObject "message" read') message)
  where
    read' fields = do
        identifier <- fields .: "id"
        model <- fields .: "model"
        reason <- fields .:? "stop_reason" .!= "end_turn"
        usage <- fields .: "usage"
        content <- fields .: "content"
        let blocks = Maybe.mapMaybe (Aeson.Types.parseMaybe Aeson.parseJSON) content
            text = Text.concat [words' | Messages.TextBlock words' <- blocks]
            thought = Text.concat [thinking | Messages.ThinkingBlock thinking _ <- blocks]
            calls = [typed "function" ["id" .= callID, "function" .= Aeson.object ["name" .= name, "arguments" .= Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode input))]] | Messages.ToolUseBlock{callID, name, input} <- blocks]
        pure $
            Aeson.object
                [ "id" .= named identifier
                , "object" .= ("chat.completion" :: Text)
                , "created" .= created
                , "model" .= (model :: Text)
                , "choices"
                    .= [ Aeson.object
                            [ "index" .= (0 :: Int)
                            , "message" .= Aeson.object (["role" .= ("assistant" :: Text), "content" .= (if Text.null text && not (null calls) then Aeson.Null else Aeson.String text), "refusal" .= Aeson.Null] <> ["reasoning_content" .= thought | not (Text.null thought)] <> ["tool_calls" .= calls | not (null calls)])
                            , "logprobs" .= Aeson.Null
                            , "finish_reason" .= finishOf reason
                            ]
                       ]
                , "usage" .= usageOf usage
                ]

-- | What the chunks of a completion have in common, how many calls it has made, whether the last has no arguments yet, and the usage so far.
data Chunk = Chunk {identifier :: Text, model :: Text, created :: Int, calls :: Int, silent :: Bool, usage :: Aeson.Object}

-- | Writes the chunks, and the usage after them if it is counted.
chunks :: Bool -> Chunk -> Scribe
chunks counted chunk = Scribe \event -> Maybe.fromMaybe (chunks counted chunk, []) (Aeson.Types.parseMaybe (Aeson.withObject "event" \fields -> fields .: "type" >>= said fields) event)
  where
    said :: Aeson.Object -> Text -> Aeson.Types.Parser (Scribe, [ByteString])
    said fields = \case
        "message_start" -> do
            message <- fields .: "message"
            identifier <- message .: "id"
            usage <- message .:? "usage" .!= mempty
            let begun = chunk{identifier = named identifier, usage}
            writing begun [delta begun ["role" .= ("assistant" :: Text), "content" .= ("" :: Text)]]
        "content_block_start" -> do
            block <- fields .: "content_block"
            kind <- block .: "type"
            if kind == ("tool_use" :: Text)
                then do
                    callID <- block .: "id"
                    name <- block .: "name"
                    writing chunk{calls = chunk.calls + 1, silent = True} [delta chunk ["tool_calls" .= [typed "function" ["index" .= chunk.calls, "id" .= (callID :: Text), "function" .= Aeson.object ["name" .= (name :: Text), "arguments" .= ("" :: Text)]]]]]
                else writing chunk []
        "content_block_delta" -> do
            more <- fields .: "delta"
            more .: "type" >>= \case
                "text_delta" -> more .: "text" >>= \text -> writing chunk [delta chunk ["content" .= (text :: Text)]]
                "thinking_delta" -> more .: "thinking" >>= \text -> writing chunk [delta chunk ["reasoning_content" .= (text :: Text)]]
                "input_json_delta" -> more .: "partial_json" >>= \json -> if Text.null json then writing chunk [] else writing chunk{silent = False} [arguments json]
                other -> fail ("a delta of type " <> Text.unpack other)
        "content_block_stop" | chunk.silent -> writing chunk{silent = False} [arguments "{}"]
        "message_delta" -> do
            reason <- fields .: "delta" >>= (.: "stop_reason")
            usage <- fields .:? "usage" .!= mempty
            writing chunk{usage = usage <> chunk.usage} [SSE.event (chunkOf chunk [Aeson.object ["index" .= (0 :: Int), "delta" .= Aeson.object [], "logprobs" .= Aeson.Null, "finish_reason" .= finishOf reason]] [])]
        "message_stop" -> writing chunk ([SSE.event (chunkOf chunk [] ["usage" .= usageOf (Aeson.Object chunk.usage)]) | counted] <> ["data: [DONE]\n\n"])
        "error" -> do
            why <- fields .: "error"
            wrong <- Served.problem <$> why .: "type" <*> why .: "message"
            writing chunk [SSE.event wrong]
        _ -> writing chunk []
    writing after lines' = pure (chunks counted after, lines')
    arguments json = delta chunk ["tool_calls" .= [Aeson.object ["index" .= (chunk.calls - 1), "function" .= Aeson.object ["arguments" .= (json :: Text)]]]]
    delta of' fields = SSE.event (chunkOf of' [Aeson.object ["index" .= (0 :: Int), "delta" .= Aeson.object fields, "logprobs" .= Aeson.Null, "finish_reason" .= Aeson.Null]] [])
    chunkOf Chunk{identifier, model, created} choices fields = Aeson.object (["id" .= identifier, "object" .= ("chat.completion.chunk" :: Text), "created" .= created, "model" .= model, "choices" .= (choices :: [Aeson.Value])] <> fields)
