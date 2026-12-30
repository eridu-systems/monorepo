-- | An OpenAI-compatible Chat Completions API, streamed. Here are its requests and its chunks, with the usage the stream ends with (@stream_options.include_usage@), cached tokens included where the API reports them. The thinking of the turn in progress goes back as @reasoning_content@, which the APIs that give it ask for while the turn's tool calls go on.
--
-- Meant to be imported qualified, as @ChatCompletions@.
module Merkavah.Inference.ChatCompletions (wire, body) where

import Control.Applicative ((<|>))
import Data.Aeson ((.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Inference.Message qualified as Message
import Merkavah.Inference.Render qualified as Render
import Merkavah.Inference.Request qualified as Request
import Merkavah.Inference.Response qualified as Response
import Merkavah.Inference.Wire qualified as Wire

-- | How the Chat Completions API takes and gives conversations.
wire :: Wire.Wire
wire =
    Wire.Wire
        { path = "/chat/completions"
        , headers = \_ given -> [("content-type", "application/json"), ("accept", "text/event-stream")] <> [("authorization", "Bearer " <> key) | Just key <- [given]]
        , body
        , newStream = \_ -> Stream{model = Nothing, text = "", reasoning = "", summarised = False, signature = "", encrypted = [], calls = Map.empty, cost = Nothing, usage = Nothing, finishReason = Nothing}
        , accumulate
        , conclude
        }

-- | The body of a request: the system prompt as system messages, each result as a @tool@ message after the turn of its call, the harness's later notes as @developer@ messages (a tagged user message for the models that refuse them), and the reasoning effort.
body :: Request.Request -> Either Render.Malformed Aeson.Value
body request = do
    -- it has no late results of its own
    let tools = filter (/= Request.wait) request.tools
    Render.Rendering{system, turns} <- Render.render request{Request.tools}
    let loopStart = last (-1 : [position | (position, Render.UserTurn [] _) <- zip [0 :: Int ..] turns])
        encoded = concat [encodeTurn request.model (position > loopStart) turn | (position, turn) <- zip [0 ..] turns]
    pure . Aeson.object $
        [ "model" .= request.model
        , "stream" .= True
        , "stream_options" .= Aeson.object ["include_usage" .= True]
        , "reasoning_effort" .= effortName request.effort
        , "messages" .= ([Aeson.object ["role" .= ("system" :: Text), "content" .= text] | rich <- system, let { text = plain rich }, not (Text.null text)] <> encoded)
        ]
            <> ["session_id" .= session | Just session <- [request.session]]
            <> ["max_tokens" .= maxOutput | Just maxOutput <- [request.maxOutput]]
            <> ["tools" .= [Aeson.object ["type" .= ("function" :: Text), "function" .= Aeson.object ["name" .= name, "description" .= description, "parameters" .= schema]] | Request.Tool{name, description, schema} <- tools] | not (null tools)]

effortName :: Request.Effort -> Text
effortName = \case
    Request.Max -> "xhigh"
    effort -> Text.toLower (Text.pack (show effort))

plain :: Message.Rich -> Text
plain rich = Text.concat [text | Message.Text text <- rich]

encodeTurn :: Text -> Bool -> Render.Turn -> [Aeson.Value]
encodeTurn model keepReasoning = \case
    Render.ModelTurn outputs ->
        [ Aeson.object $
            ["role" .= ("assistant" :: Text), "content" .= text]
                <> ["reasoning_content" .= reasoning | keepReasoning, not (Text.null reasoning)]
                <> ["tool_calls" .= [Aeson.object ["id" .= callID, "type" .= ("function" :: Text), "function" .= Aeson.object ["name" .= tool, "arguments" .= Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode arguments))]] | Message.Call{callID, tool, arguments} <- calls] | not (null calls)]
        | not (Text.null text && null calls)
        ]
      where
        text = Text.concat [plain rich | Render.Spoke rich <- outputs]
        reasoning = Text.concat [text' | Render.Reasoned Message.Thought{text = text', form = Message.Full, signature = Nothing} <- outputs]
        calls = [call | Render.Called call <- outputs]
    Render.UserTurn results said ->
        [Aeson.object ["role" .= ("tool" :: Text), "tool_call_id" .= callID, "content" .= Text.intercalate "\n" (filter (not . Text.null) (plain output : [omission file | file <- output, isFile file]))] | Render.Ended Message.Result{callID, output} <- results]
            <> concatMap saying said
  where
    saying = \case
        Render.Told rich -> [userMessage rich | any (not . emptyText) rich]
        Render.Reminded rich
            | takesDeveloper model -> [Aeson.object ["role" .= ("developer" :: Text), "content" .= plain rich]]
            | otherwise -> [userMessage [Message.Text (Render.reminded (plain rich))]]
    emptyText = \case Message.Text text -> Text.null text; _ -> False
    userMessage rich = Aeson.object ["role" .= ("user" :: Text), "content" .= content]
      where
        content
            | Render.takesFiles model && any isFile rich = Aeson.toJSON (concatMap part rich)
            | otherwise = Aeson.toJSON (Text.intercalate "\n" (filter (not . Text.null) [plain rich] <> [omission file | file <- rich, isFile file]))
    isFile = \case Message.Text{} -> False; _ -> True
    part = \case
        Message.Text text -> [Aeson.object ["type" .= ("text" :: Text), "text" .= text] | not (Text.null text)]
        file -> [Maybe.fromMaybe (Aeson.object ["type" .= ("text" :: Text), "text" .= omission file]) (filePart file)]

omission :: Message.Part -> Text
omission = \case
    Message.File{mediaType} -> "[a file of type " <> mediaType <> " was left out: the model can't take it]"
    part -> Message.inWords [part]

takesDeveloper :: Text -> Bool
takesDeveloper model = not (any (`Text.isInfixOf` Text.toLower model) ["gemini", "claude"])

filePart :: Message.Part -> Maybe Aeson.Value
filePart = \case
    Message.File{mediaType, content}
        | "image/" `Text.isPrefixOf` mediaType -> Just (Aeson.object ["type" .= ("image_url" :: Text), "image_url" .= Aeson.object ["url" .= dataURL]])
        | "audio/" `Text.isPrefixOf` mediaType -> Just (Aeson.object ["type" .= ("input_audio" :: Text), "input_audio" .= Aeson.object ["data" .= base64, "format" .= audioFormat]])
        | "video/" `Text.isPrefixOf` mediaType -> Just (Aeson.object ["type" .= ("video_url" :: Text), "video_url" .= Aeson.object ["url" .= dataURL]])
        | mediaType == "application/pdf" -> Just (Aeson.object ["type" .= ("file" :: Text), "file" .= Aeson.object ["filename" .= ("document.pdf" :: Text), "file_data" .= dataURL]])
        | otherwise -> Nothing
      where
        base64 = Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64 content)
        dataURL = "data:" <> mediaType <> ";base64," <> base64
        audioFormat = case Text.drop (Text.length "audio/") mediaType of
            "mpeg" -> "mp3"
            "x-wav" -> "wav"
            "wave" -> "wav"
            "x-flac" -> "flac"
            "x-m4a" -> "m4a"
            "mp4" -> "m4a"
            subtype -> subtype
    _ -> Nothing

data Call = Call {callID :: Message.CallID, tool :: Text, json :: Text}

data Stream = Stream
    { model :: Maybe Text
    , text :: Text
    , reasoning :: Text
    , summarised :: Bool
    , signature :: Text
    , encrypted :: [Text]
    , calls :: Map.Map Int Call
    , cost :: Maybe Double
    , usage :: Maybe Response.Usage
    , finishReason :: Maybe Text
    }

accumulate :: Aeson.Value -> Stream -> Either Text ([Message.Coming], Stream)
accumulate chunk stream = case Aeson.Types.parse (Aeson.withObject "chunk" parseChunk) chunk of
    Aeson.Error why -> Left (Text.pack why)
    -- it doesn't say when a part is whole
    Aeson.Success next -> Right ([], next)
  where
    parseChunk object = do
        failure <- object .:? "error"
        mapM_ (\problem -> (problem .:? "message") >>= fail . Text.unpack . Maybe.fromMaybe "the API failed mid-stream") (failure :: Maybe Aeson.Object)
        choices <- Maybe.fromMaybe [] <$> object .:? "choices"
        reported <- object .:? "usage"
        let withChoices = foldl (\parsed choice -> parsed >>= withChoice choice) (pure stream) (choices :: [Aeson.Object])
        model <- object .:? "model"
        withChoices >>= \next -> maybe (pure next{model = model <|> next.model}) (\counted -> (\(cost, usage) -> next{model = model <|> next.model, cost, usage}) <$> usageOf counted) reported
    withChoice choice current = do
        delta <- Maybe.fromMaybe mempty <$> choice .:? "delta"
        content <- delta .:? "content"
        reasoning <- (<|>) <$> delta .:? "reasoning" <*> delta .:? "reasoning_content"
        details <- Maybe.fromMaybe [] <$> delta .:? "reasoning_details"
        toolCalls <- Maybe.fromMaybe [] <$> delta .:? "tool_calls"
        reason <- choice .:? "finish_reason"
        calls <- foldl (\parsed call -> parsed >>= withCall call) (pure current.calls) (toolCalls :: [Aeson.Object])
        pure
            current
                { text = current.text <> Maybe.fromMaybe "" content
                , reasoning = current.reasoning <> Maybe.fromMaybe (Text.concat [Maybe.fromMaybe "" (detail `stringField` "text" <|> detail `stringField` "summary") | detail <- details]) reasoning
                , summarised = current.summarised || any (\detail -> detail `stringField` "type" == Just "reasoning.summary") details
                , signature = current.signature <> Text.concat [Maybe.fromMaybe "" (detail `stringField` "signature") | detail <- details, detail `stringField` "type" == Just "reasoning.text"]
                , encrypted = current.encrypted <> [encryptedData | detail <- details, detail `stringField` "type" == Just "reasoning.encrypted", Just encryptedData <- [detail `stringField` "data"]]
                , calls
                , finishReason = reason <|> current.finishReason
                }
    withCall call calls = do
        index <- Maybe.fromMaybe 0 <$> call .:? "index"
        function <- Maybe.fromMaybe mempty <$> call .:? "function"
        callID <- fmap Message.CallID <$> call .:? "id"
        name <- function .:? "name"
        arguments <- function .:? "arguments"
        let extend previous = previous{callID = Maybe.fromMaybe previous.callID callID, tool = Maybe.fromMaybe previous.tool name, json = previous.json <> Maybe.fromMaybe "" arguments}
        pure (Map.alter (Just . extend . Maybe.fromMaybe Call{callID = Message.CallID "", tool = "", json = ""}) index calls)
    usageOf counted = do
        prompt <- counted .:? "prompt_tokens"
        completion <- counted .:? "completion_tokens"
        cost <- counted .:? "cost"
        details <- counted .:? "prompt_tokens_details"
        (cacheRead, cacheWrite) <- maybe (pure (0, 0)) (\counts -> (,) <$> (Maybe.fromMaybe 0 <$> counts .:? "cached_tokens") <*> (Maybe.fromMaybe 0 <$> counts .:? "cache_write_tokens")) (details :: Maybe Aeson.Object)
        pure (cost, (\sent output -> Response.Usage{input = sent - cacheRead - cacheWrite, cacheRead, cacheWrite, output}) <$> prompt <*> completion)
    stringField object key = Aeson.Types.parseMaybe (Aeson.Types..: key) object :: Maybe Text

conclude :: Stream -> ([Message.Message], Wire.Concluded)
conclude stream = (output, Wire.Concluded{usage = stream.usage, cost = stream.cost, stop})
  where
    output =
        [Message.Thinking Message.Thought{text = stream.reasoning, form, signature = if Text.null stream.signature then Nothing else Just stream.signature} | not (Text.null stream.reasoning)]
            <> [Message.Thinking Message.Thought{text = "", form = Message.Redacted, signature = Just encryptedData} | encryptedData <- stream.encrypted]
            <> [Message.Assistant [Message.Text stream.text] | not (Text.null stream.text)]
            <> [ Message.ToolCall Message.Call{callID = call.callID, tool = call.tool, arguments = Maybe.fromMaybe (Aeson.object []) (if Text.null call.json then Nothing else Aeson.decodeStrict (Text.Encoding.encodeUtf8 call.json))}
               | call <- Map.elems stream.calls
               ]
    stop = case stream.finishReason of
        Just "length" -> Response.Truncated
        Just "content_filter" -> Response.Refused
        _ -> Response.Finished
    form = if stream.summarised then Message.Summarised else maybe Message.Full Render.thoughtFormOf stream.model
