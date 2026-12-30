-- | Anthropic's Messages API, streamed. Here are its requests, with prompt caching (@cache_control@ on the system prompt, on the conversation's last block, and on the one that the last request ended with, which the API would not look for further back than twenty blocks: so each request reads what the one before wrote), and its events.
--
-- Meant to be imported qualified, as @Messages@.
module Merkavah.Inference.Messages (wire, body) where

import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Inference.Message qualified as Message
import Merkavah.Inference.Picture (heaviest)
import Merkavah.Inference.Render qualified as Render
import Merkavah.Inference.Request qualified as Request
import Merkavah.Inference.Response qualified as Response
import Merkavah.Inference.Wire qualified as Wire

-- | How the Messages API takes and gives conversations.
wire :: Wire.Wire
wire =
    Wire.Wire
        { path = "/messages"
        , headers = \request given -> [("anthropic-version", "2023-06-01"), ("content-type", "application/json"), ("accept", "text/event-stream")] <> [("anthropic-beta", "thinking-display-titles-2026-12-01") | request.thoughts == Request.Titles] <> [("x-api-key", key) | Just key <- [given]]
        , body
        , newStream = \request -> Stream{thoughts = request.thoughts, model = Nothing, partials = Map.empty, usage = mempty, cost = Nothing, stopReason = Nothing}
        , accumulate
        , conclude = \stream -> ([], Wire.Concluded{usage = usageOf stream.usage, cost = stream.cost, stop = stopOf stream.stopReason})
        }

-- | The body of a request: the system prompt, the turns with each tool result in the user turn after its call, and the thinking as the effort asks.
body :: Request.Request -> Either Render.Malformed Aeson.Value
body request = do
    Render.Rendering{system, turns} <- Render.render request
    let systemBlocks = [textBlock text | rich <- system, let text = plain rich, not (Text.null text)]
    pure . Aeson.object $
        [ "model" .= request.model
        , "max_tokens" .= Maybe.fromMaybe 32000 request.maxOutput
        , "stream" .= True
        , "messages" .= encodeTurns (Render.takesFiles request.model) turns
        ]
            <> ["system" .= markedLast systemBlocks | not (null systemBlocks)]
            <> effort
            <> ["tools" .= map declaration request.tools | not (null request.tools)]
  where
    effort = case request.effort of
        Request.None -> ["thinking" .= Aeson.object ["type" .= ("disabled" :: Text)]]
        level -> ["thinking" .= Aeson.object ["type" .= ("adaptive" :: Text), "display" .= display], "output_config" .= Aeson.object ["effort" .= Text.toLower (Text.pack (show level))]]

    display :: Text
    display = case request.thoughts of
        Request.Summaries -> "summarized"
        Request.Titles -> "titles"

declaration :: Request.Tool -> Aeson.Value
declaration tool@Request.Tool{name, description, schema}
    | tool == Request.wait = Aeson.object ["type" .= ("wait_20261101" :: Text), "name" .= name]
    | otherwise = Aeson.object ["name" .= name, "description" .= description, "input_schema" .= schema]

cacheControl :: Aeson.Value
cacheControl = Aeson.object ["type" .= ("ephemeral" :: Text), "ttl" .= ("1h" :: Text)]

markedLast :: [Aeson.Value] -> [Aeson.Value]
markedLast = \case
    [] -> []
    [final] -> [cached final]
    block : rest -> block : markedLast rest
  where
    cached = \case
        Aeson.Object fields -> Aeson.Object (KeyMap.insert "cache_control" cacheControl fields)
        other -> other

encodeTurns :: Bool -> [Render.Turn] -> [Aeson.Value]
encodeTurns hears turns = reverse (withNewestMarked 2 (reverse [encoded | turn <- turns, let encoded = encodeTurn hears turn, not (null (snd encoded))]))
  where
    -- the user side's last turn is where this request ends, and the one before it where the last request did
    withNewestMarked :: Int -> [(Text, [Aeson.Value])] -> [Aeson.Value]
    withNewestMarked left = \case
        ("user", content) : earlier | left > 0 -> message "user" (markedLast content) : withNewestMarked (left - 1) earlier
        (role, content) : earlier -> message role content : withNewestMarked left earlier
        [] -> []
    message :: Text -> [Aeson.Value] -> Aeson.Value
    message role content = Aeson.object ["role" .= role, "content" .= content]

-- | A sound in a result goes after the results: relayer's agy would give it to the model as Base64 there.
encodeTurn :: Bool -> Render.Turn -> (Text, [Aeson.Value])
encodeTurn hears = \case
    Render.ModelTurn outputs -> ("assistant", concatMap outputBlocks outputs)
    Render.UserTurn results said -> ("user", map (givenBlock hears . fst) given <> concatMap (concatMap (fileBlocks hears) . snd) given <> concatMap (saidBlocks hears) said)
      where
        given = [if hears then withoutSounds result else (result, []) | result <- results]

outputBlocks :: Render.Output -> [Aeson.Value]
outputBlocks = \case
    Render.Spoke rich -> [textBlock text | Message.Text text <- rich, not (Text.null text)]
    Render.Reasoned Message.Thought{form = Message.Redacted, signature} -> [Aeson.object ["type" .= ("redacted_thinking" :: Text), "data" .= encrypted] | Just encrypted <- [signature]]
    Render.Reasoned Message.Thought{text, signature} -> [Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= text, "signature" .= signed] | Just signed <- [signature]]
    Render.Called Message.Call{callID = Message.CallID callID, tool, arguments} -> [Aeson.object ["type" .= ("tool_use" :: Text), "id" .= callID, "name" .= tool, "input" .= arguments]]

withoutSounds :: Render.Given -> (Render.Given, Message.Rich)
withoutSounds = \case
    Render.Ended result | (sounds, output) <- List.partition Message.isSound result.output -> (Render.Ended result{Message.output}, sounds)
    running -> (running, [])

saidBlocks :: Bool -> Render.Said -> [Aeson.Value]
saidBlocks hears = \case
    Render.Told rich -> concatMap (partBlocks hears) rich
    Render.Reminded rich -> [textBlock (Render.reminded text) | let { text = plain rich }, not (Text.null text)] <> concatMap (fileBlocks hears) rich

givenBlock :: Bool -> Render.Given -> Aeson.Value
givenBlock hears = \case
    Render.Ended Message.Result{callID, failed, output} -> resultBlock hears callID output ("is_error" .= failed)
    Render.Running callID output -> resultBlock hears callID output ("status" .= ("running" :: Text))

resultBlock :: Bool -> Message.CallID -> Message.Rich -> Aeson.Types.Pair -> Aeson.Value
resultBlock hears (Message.CallID callID) output standing =
    Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= callID, "content" .= content, standing]
  where
    content
        | all isText output = Aeson.toJSON (Text.concat [text | Message.Text text <- output])
        | otherwise = Aeson.toJSON (concatMap (partBlocks hears) output)
    isText = \case Message.Text{} -> True; _ -> False

plain :: Message.Rich -> Text
plain rich = Text.concat [text | Message.Text text <- rich]

textBlock :: Text -> Aeson.Value
textBlock text = Aeson.object ["type" .= ("text" :: Text), "text" .= text]

partBlocks :: Bool -> Message.Part -> [Aeson.Value]
partBlocks hears = \case
    Message.Text text -> [textBlock text | not (Text.null text)]
    file -> fileBlocks hears file

base64Source :: Text -> ByteString.ByteString -> Aeson.Value
base64Source mediaType content = Aeson.object ["type" .= ("base64" :: Text), "media_type" .= mediaType, "data" .= Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64 content)]

-- | A picture, or for a model that hears a sound, which is a block of relayer's own.
fileBlocks :: Bool -> Message.Part -> [Aeson.Value]
fileBlocks hears = \case
    Message.Text{} -> []
    part@Message.File{mediaType, content} | hears && Message.isSound part -> [Aeson.object ["type" .= ("file" :: Text), "source" .= base64Source mediaType content]]
    Message.File{mediaType, content} -> case (imageType content, ByteString.length content > heaviest) of
        (Just detected, False) -> [Aeson.object ["type" .= ("image" :: Text), "source" .= base64Source detected content]]
        _ -> [textBlock ("[a file of type " <> mediaType <> " was left out: the model can't take it]")]

imageType :: ByteString.ByteString -> Maybe Text
imageType bytes
    | "\x89PNG\r\n\x1a\n" `ByteString.isPrefixOf` bytes = Just "image/png"
    | "\xff\xd8\xff" `ByteString.isPrefixOf` bytes = Just "image/jpeg"
    | any (`ByteString.isPrefixOf` bytes) ["GIF87a", "GIF89a"] = Just "image/gif"
    | "RIFF" `ByteString.isPrefixOf` bytes && ByteString.take 4 (ByteString.drop 8 bytes) == "WEBP" = Just "image/webp"
    | otherwise = Nothing

data Partial = PartialText Text | PartialThinking Text Text | PartialRedacted Text | PartialToolUse {callID :: Message.CallID, tool :: Text, json :: Text}

data Stream = Stream
    { thoughts :: Request.Thoughts
    , model :: Maybe Text
    , partials :: Map.Map Int Partial
    , usage :: Map.Map Text Int
    -- ^ The counts that the events have said, a later one's over an earlier one's: the API says the input's in the first event, relayer all of a Gemini model's in the last.
    , cost :: Maybe Double
    , stopReason :: Maybe Text
    }

-- | Unknown without the input's count or the output's; a cache that isn't counted wasn't used.
usageOf :: Map.Map Text Int -> Maybe Response.Usage
usageOf counts = (\input output -> Response.Usage{input, cacheRead = cached "cache_read_input_tokens", cacheWrite = cached "cache_creation_input_tokens", output}) <$> Map.lookup "input_tokens" counts <*> Map.lookup "output_tokens" counts
  where
    cached name = Map.findWithDefault 0 name counts

stopOf :: Maybe Text -> Response.Stop
stopOf = \case
    Just "max_tokens" -> Response.Truncated
    Just "refusal" -> Response.Refused
    _ -> Response.Finished

accumulate :: Aeson.Value -> Stream -> Either Text ([Message.Coming], Stream)
accumulate event stream = case Aeson.Types.parse (Aeson.withObject "event" (\object -> object .: "type" >>= handle object)) event of
    Aeson.Error why -> Left (Text.pack why)
    Aeson.Success accumulated -> Right accumulated
  where
    handle :: Aeson.Object -> Text -> Aeson.Types.Parser ([Message.Coming], Stream)
    handle object = \case
        "message_start" -> do
            message <- object .: "message"
            usage <- message .: "usage"
            model <- message .:? "model"
            pure ([], stream{model, usage = counts usage})
        "content_block_start" -> do
            index <- object .: "index"
            block <- object .: "content_block"
            partial <-
                block .: "type" >>= \case
                    ("text" :: Text) -> PartialText <$> block .: "text"
                    "thinking" -> PartialThinking <$> block .: "thinking" <*> (Maybe.fromMaybe "" <$> block .:? "signature")
                    "tool_use" -> (\callID tool -> PartialToolUse{callID = Message.CallID callID, tool, json = ""}) <$> block .: "id" <*> block .: "name"
                    "redacted_thinking" -> PartialRedacted <$> block .: "data"
                    other -> fail ("a content block of type " <> Text.unpack other)
            pure ([], stream{partials = Map.insert index partial stream.partials})
        "content_block_delta" -> do
            index <- object .: "index"
            delta <- object .: "delta"
            delta .: "type" >>= \case
                ("text_delta" :: Text) -> extend index (\more -> \case PartialText text -> PartialText (text <> more); other -> other) =<< delta .: "text"
                "thinking_delta" -> do
                    thought <- delta .: "thinking"
                    (_, extended) <- extend index (\more -> \case PartialThinking text signature -> PartialThinking (text <> more) signature; other -> other) thought
                    -- a title comes whole
                    pure ([Message.Title title | stream.thoughts == Request.Titles, let title = Text.strip thought, not (Text.null title)], extended)
                "signature_delta" -> extend index (\more -> \case PartialThinking text signature -> PartialThinking text (signature <> more); other -> other) =<< delta .: "signature"
                "input_json_delta" -> extend index (\more -> \case partial@PartialToolUse{} -> partial{json = partial.json <> more}; other -> other) =<< delta .: "partial_json"
                _ -> pure ([], stream)
        "content_block_stop" -> do
            index <- object .: "index"
            case Map.lookup index stream.partials of
                Nothing -> pure ([], stream)
                Just partial -> do
                    block <- complete (Render.thoughtFormOf (Maybe.fromMaybe "claude" stream.model)) partial
                    pure ([Message.Whole block], stream{partials = Map.delete index stream.partials})
        "message_delta" -> do
            delta <- object .: "delta"
            reason <- delta .:? "stop_reason"
            reported <- object .:? "usage"
            cost <- maybe (pure Nothing) (.:? "cost") reported
            pure ([], stream{stopReason = reason, cost, usage = foldMap counts reported <> stream.usage})
        "error" -> do
            problem <- object .: "error"
            kind <- problem .: "type"
            message <- problem .: "message"
            fail (Text.unpack (kind <> ": " <> message))
        _ -> pure ([], stream)
    extend index change more = pure ([], stream{partials = Map.adjust (change more) index stream.partials})
    counts = Map.mapMaybe (Aeson.Types.parseMaybe Aeson.parseJSON) . KeyMap.toMapText

complete :: Message.ThoughtForm -> Partial -> Aeson.Types.Parser Message.Message
complete form = \case
    PartialText text -> pure (Message.Assistant [Message.Text text])
    PartialThinking text signature -> pure (Message.Thinking Message.Thought{text, form, signature = Just signature})
    PartialRedacted encrypted -> pure (Message.Thinking Message.Thought{text = "", form = Message.Redacted, signature = Just encrypted})
    PartialToolUse{callID, tool, json} ->
        either fail (\arguments -> pure (Message.ToolCall Message.Call{callID, tool, arguments})) $
            if Text.null json then Right (Aeson.object []) else Aeson.eitherDecode (ByteString.Lazy.fromStrict (Text.Encoding.encodeUtf8 json))
