-- | OpenAI's Responses API, as programs speak it: @POST /v1/responses@, with the whole conversation in each request, as nothing of a response is kept.
--
-- The models get functions alone. A tool of a namespace is one whose name has the namespace before it, and a tool that takes any text one with an @input@.
--
-- Meant to be imported qualified, as @Responses@.
module Relayer.Served.Responses (
    served,
) where

import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event (Event (..))
import Relayer.Messages.Event qualified as Event
import Relayer.OpenAI.API (typed)
import Relayer.Served (Scribe (..), Served (..), Turn (..))
import Relayer.Served qualified as Served

-- | The tools that aren't plain functions, by the name that the model has for them.
type Tools = Map.Map Text Special

data Special = Namespaced {namespace :: Text, name :: Text} | Custom

-- | The request, which came at that time (seconds since the epoch).
served :: Int -> Aeson.Object -> Aeson.Types.Parser Served
served created body = do
    kept <- body .:? "previous_response_id"
    Monad.when (Maybe.isJust (kept :: Maybe Text)) (fail "previous_response_id: no response is kept here; send the whole conversation")
    model <- body .: "model"
    instructions <- body .:? "instructions" .!= ""
    turns <-
        body .: "input" >>= \case
            Aeson.String text -> pure [Said Messages.User [Messages.TextBlock text]]
            items -> Aeson.parseJSON items >>= fmap Maybe.catMaybes . traverse item
    (system, messages) <- Served.conversationOf ([System instructions | not (Text.null instructions)] <> turns)
    declared <- body .:? "tools" .!= [] >>= fmap concat . traverse tool
    (thinking, effort) <- body .:? "reasoning" .!= mempty >>= (.:? "effort") >>= Served.effortOf
    maxTokens <- body .:? "max_output_tokens"
    stream <- body .:? "stream" .!= False
    temperature <- body .:? "temperature"
    topP <- body .:? "top_p"
    toolChoice <- body .:? "tool_choice" >>= traverse choice
    oneCall <- maybe False not <$> body .:? "parallel_tool_calls"
    format <- body .:? "text" .!= mempty >>= (.:? "format") >>= maybe (pure Nothing) formatOf
    let tools = Map.fromList [(declaration.name, special) | (declaration, Just special) <- declared]
    pure
        Served
            { asked = Messages.Request{wait = Nothing, display = Messages.Summarized, stopSequences = [], tools = map fst declared, ..}
            , whole = \message -> Maybe.fromMaybe message (Aeson.Types.parseMaybe (responseOf tools created) message)
            , streamed = events tools created Writing{reply = Event.emptyReply, identifier = "", model, sequenceNumber = 0}
            }

-- | What an item of the input says, if a model that isn't OpenAI's can be told it.
item :: Aeson.Object -> Aeson.Types.Parser (Maybe Turn)
item fields =
    fields .:? "type" .!= ("message" :: Text) >>= \case
        "message" -> do
            content <- fields .: "content" >>= Served.textual part
            fields .: "role" >>= \case
                "user" -> pure (Just (Said Messages.User content))
                "assistant" -> pure (Just (Said Messages.Assistant content))
                role | role `elem` ["system", "developer" :: Text] -> pure (Just (System (Text.concat [text | Messages.TextBlock text <- content])))
                other -> fail ("unknown role " <> Text.unpack other)
        "reasoning" -> do
            summary <- fields .:? "summary" .!= [] >>= traverse (.: "text")
            sealed <- fields .:? "encrypted_content" .!= ""
            pure (Just (Said Messages.Assistant [maybe (Messages.ThinkingBlock (Text.intercalate "\n\n" summary) sealed) Messages.RedactedThinkingBlock (Text.stripPrefix redacted sealed)]))
        "function_call" -> do
            space <- fields .:? "namespace"
            name <- fields .: "name"
            called (maybe name (`within` name) space) . Served.argumentsOf =<< fields .: "arguments"
        "custom_tool_call" -> do
            name <- fields .: "name"
            called name . inputOf =<< fields .: "input"
        "function_call_output" -> answered
        "custom_tool_call_output" -> answered
        "item_reference" -> fail "item_reference: no item is kept here; send the item itself"
        _ -> pure Nothing
  where
    called name input = (\callID -> Just (Said Messages.Assistant [Messages.ToolUseBlock{callID, name, input}])) <$> fields .: "call_id"
    answered = do
        callID <- fields .: "call_id"
        output <- fields .: "output" >>= Served.textual part
        pure (Just (Said Messages.User [Messages.ToolResultBlock{callID, output, status = Messages.Completed}]))

redacted :: Text
redacted = "redacted:"

part :: Aeson.Object -> Aeson.Types.Parser Messages.Block
part fields =
    fields .: "type" >>= \case
        "refusal" -> Messages.TextBlock <$> fields .: "refusal"
        "input_image" -> Served.pictureOf <$> fields .: "image_url"
        "input_file" -> fields .: "file_data" >>= Served.fileOf
        kind | kind `elem` ["input_text", "output_text", "text" :: Text] -> Messages.TextBlock <$> fields .: "text"
        other -> fail ("unsupported content part " <> Text.unpack other)

within :: Text -> Text -> Text
within space name = space <> "__" <> name

inputOf :: Text -> Aeson.Value
inputOf text = Aeson.object ["input" .= text]

-- | The functions that a tool is. The tools that OpenAI runs itself are left out.
tool :: Aeson.Object -> Aeson.Types.Parser [(Messages.Tool, Maybe Special)]
tool fields =
    fields .: "type" >>= \(kind :: Text) -> case kind of
        "function" -> (\declared -> [(declared, Nothing)]) <$> function
        "namespace" -> do
            namespace <- fields .: "name"
            members <- fields .: "tools" >>= fmap concat . traverse @[] tool
            pure [(Messages.Tool{name = within namespace name, description, schema}, Just Namespaced{namespace, name}) | (Messages.Tool{name, description, schema}, Nothing) <- members]
        "custom" -> do
            name <- fields .: "name"
            description <- fields .:? "description" .!= ""
            grammar <- fields .:? "format" .!= mempty >>= (.:? "definition")
            pure [(Messages.Tool{name, description = description <> maybe "" ("\n\nThe input has to match this grammar:\n" <>) grammar, schema = typed "object" ["properties" .= Aeson.object ["input" .= typed "string" []], "required" .= ["input" :: Text]]}, Just Custom)]
        _ -> pure []
  where
    function = Messages.Tool <$> fields .: "name" <*> fields .:? "description" .!= "" <*> fields .:? "parameters" .!= typed "object" []

choice :: Aeson.Value -> Aeson.Types.Parser Messages.ToolChoice
choice = \case
    Aeson.String "none" -> pure Messages.NoTool
    Aeson.String "required" -> pure Messages.AnyTool
    Aeson.Object chosen -> (Messages.NamedTool <$> chosen .: "name") <|> pure Messages.AutoTool
    _ -> pure Messages.AutoTool

formatOf :: Aeson.Object -> Aeson.Types.Parser (Maybe Aeson.Value)
formatOf format =
    format .: "type" >>= \case
        "json_schema" -> (\schema -> Just (typed "json_schema" ["schema" .= (schema :: Aeson.Value)])) <$> format .: "schema"
        "json_object" -> pure (Just (Aeson.Object format))
        other -> if other == ("text" :: Text) then pure Nothing else fail ("unknown text format " <> Text.unpack other)

-- | How far an item is.
data Progress = Begun | Whole
    deriving (Eq)

-- | The item that a block of the answer with the id is, by its index.
itemOf :: Tools -> Text -> Progress -> Int -> Messages.Block -> Aeson.Value
itemOf tools identifier progress index = \case
    Messages.TextBlock text -> typed "message" ["id" .= itemID identifier index, "role" .= ("assistant" :: Text), "status" .= status, "content" .= [textPart text | progress == Whole]]
    Messages.ThinkingBlock text signature -> typed "reasoning" ["id" .= itemID identifier index, "summary" .= [summaryPart text | not (Text.null text)], "encrypted_content" .= signature]
    Messages.RedactedThinkingBlock sealed -> typed "reasoning" ["id" .= itemID identifier index, "summary" .= ([] :: [Text]), "encrypted_content" .= (redacted <> sealed)]
    Messages.ToolUseBlock{callID, name, input} -> case Map.lookup name tools of
        Just Custom -> typed "custom_tool_call" ["id" .= itemID identifier index, "status" .= status, "call_id" .= callID, "name" .= name, "input" .= soFar (customInput input)]
        Just Namespaced{namespace, name = bare} -> functionCall callID bare input ["namespace" .= namespace]
        Nothing -> functionCall callID name input []
    other -> Messages.blockValue other
  where
    functionCall callID name input fields = typed "function_call" (["id" .= itemID identifier index, "status" .= status, "call_id" .= callID, "name" .= name, "arguments" .= soFar (argumentsText input)] <> fields)
    soFar text = if progress == Begun then "" else text
    status = case progress of
        Begun -> "in_progress" :: Text
        Whole -> "completed"

itemID :: Text -> Int -> Text
itemID identifier index = "item_" <> identifier <> "_" <> Text.pack (show index)

textPart :: Text -> Aeson.Value
textPart text = typed "output_text" ["text" .= text, "annotations" .= ([] :: [Text]), "logprobs" .= ([] :: [Text])]

summaryPart :: Text -> Aeson.Value
summaryPart text = typed "summary_text" ["text" .= text]

argumentsText :: Aeson.Value -> Text
argumentsText = Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode

customInput :: Aeson.Value -> Text
customInput = \case
    Aeson.Object fields | Just (Aeson.String text) <- Aeson.KeyMap.lookup "input" fields -> text
    other -> argumentsText other

-- | A message as a response.
responseOf :: Tools -> Int -> Aeson.Value -> Aeson.Types.Parser Aeson.Value
responseOf tools created = Aeson.withObject "message" \message -> do
    identifier <- message .: "id"
    model <- message .: "model"
    reason <- message .:? "stop_reason" .!= "end_turn"
    usage <- message .: "usage"
    blocks <- message .: "content"
    let cut = case reason :: Text of
            "max_tokens" -> Just "max_output_tokens"
            "model_context_window_exceeded" -> Just "max_output_tokens"
            "refusal" -> Just "content_filter" :: Maybe Text
            _ -> Nothing
    pure . response identifier model created (maybe "completed" (const "incomplete") cut) $
        [ "output" .= zipWith (itemOf tools identifier Whole) [0 ..] blocks
        , "usage" .= Served.usageAs "input_tokens" "output_tokens" usage
        , "incomplete_details" .= fmap (\why -> Aeson.object ["reason" .= why]) cut
        ]

response :: Text -> Text -> Int -> Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
response identifier model created status fields =
    Aeson.Object . Aeson.KeyMap.union (Aeson.KeyMap.fromList fields) . Aeson.KeyMap.fromList $
        [ "id" .= ("resp_" <> identifier)
        , "object" .= ("response" :: Text)
        , "created_at" .= created
        , "model" .= model
        , "status" .= status
        , "output" .= ([] :: [Aeson.Value])
        , "usage" .= Aeson.Null
        , "error" .= Aeson.Null
        , "incomplete_details" .= Aeson.Null
        , "tools" .= ([] :: [Aeson.Value])
        , "tool_choice" .= ("auto" :: Text)
        , "parallel_tool_calls" .= True
        , "store" .= False
        ]

-- | A response that is being written.
data Writing = Writing {reply :: Event.Reply, identifier :: Text, model :: Text, sequenceNumber :: Int}

-- | Writes the events of the response.
events :: Tools -> Int -> Writing -> Scribe
events tools created writing = Scribe \value -> Maybe.fromMaybe (events tools created writing, []) (Aeson.Types.parseMaybe (Aeson.withObject "event" \fields -> fields .: "type" >>= \name -> said fields name writing{reply = Event.accumulate Event{name, body = value} writing.reply}) value)
  where
    said :: Aeson.Object -> Text -> Writing -> Aeson.Types.Parser (Scribe, [ByteString])
    said fields kind after = case kind of
        "message_start" -> do
            identifier <- fields .: "message" >>= (.: "id")
            let begun = response identifier after.model created "in_progress" []
            saying after{identifier} [("response.created", ["response" .= begun]), ("response.in_progress", ["response" .= begun])]
        "content_block_start" -> do
            index <- fields .: "index"
            block <- fields .: "content_block"
            saying after $
                ("response.output_item.added", ["output_index" .= index, "item" .= itemOf tools after.identifier Begun index block]) : case block of
                    Messages.TextBlock _ -> [("response.content_part.added", at index <> ["content_index" .= zero, "part" .= textPart ""])]
                    Messages.ThinkingBlock _ _ -> [("response.reasoning_summary_part.added", at index <> ["summary_index" .= zero, "part" .= summaryPart ""])]
                    _ -> []
        "content_block_delta" -> do
            index <- fields .: "index"
            delta <- fields .: "delta"
            delta .: "type" >>= \case
                "text_delta" -> delta .: "text" >>= \text -> saying after [("response.output_text.delta", at index <> ["content_index" .= zero, "delta" .= (text :: Text), "logprobs" .= ([] :: [Text])])]
                "thinking_delta" -> delta .: "thinking" >>= \text -> saying after [("response.reasoning_summary_text.delta", at index <> ["summary_index" .= zero, "delta" .= (text :: Text)])]
                "input_json_delta" | Just (Messages.ToolUseBlock{name}) <- blockAt index, not (isCustom name) -> delta .: "partial_json" >>= \json -> saying after [("response.function_call_arguments.delta", at index <> ["delta" .= (json :: Text)])]
                other -> if other `elem` ["signature_delta", "input_json_delta" :: Text] then saying after [] else fail "an unknown delta"
        "content_block_stop" -> do
            index <- fields .: "index"
            let ending made = saying after (made <> [("response.output_item.done", ["output_index" .= index, "item" .= fmap (itemOf tools after.identifier Whole index) (blockAt index)])])
            ending case blockAt index of
                Just (Messages.TextBlock text) -> [("response.output_text.done", at index <> ["content_index" .= zero, "text" .= text, "logprobs" .= ([] :: [Text])]), ("response.content_part.done", at index <> ["content_index" .= zero, "part" .= textPart text])]
                Just (Messages.ThinkingBlock text _) -> [("response.reasoning_summary_text.done", at index <> ["summary_index" .= zero, "text" .= text]), ("response.reasoning_summary_part.done", at index <> ["summary_index" .= zero, "part" .= summaryPart text])]
                Just Messages.ToolUseBlock{name, input}
                    | isCustom name -> [("response.custom_tool_call_input.delta", at index <> ["delta" .= customInput input]), ("response.custom_tool_call_input.done", at index <> ["input" .= customInput input])]
                    | otherwise -> [("response.function_call_arguments.done", at index <> ["name" .= name, "arguments" .= argumentsText input])]
                _ -> []
        "message_stop" -> do
            message <- maybe (fail "no message") pure (Event.replyMessage after.reply)
            done <- responseOf tools created message
            saying after [(if Event.stopReason after.reply `elem` map Just ["max_tokens", "model_context_window_exceeded", "refusal"] then "response.incomplete" else "response.completed", ["response" .= done])]
        "error" -> do
            why <- fields .: "error"
            wrong <- Served.problem <$> why .: "type" <*> why .: "message"
            failed <- Aeson.withObject "problem" (.: "error") wrong
            saying after [("response.failed", ["response" .= response after.identifier after.model created "failed" ["error" .= (failed :: Aeson.Value)]])]
        _ -> saying after []
      where
        blockAt index = Map.lookup index (Map.fromList (zip [0 :: Int ..] (Event.replyContent after.reply)))
        at index = ["item_id" .= itemID after.identifier index, "output_index" .= index]
    isCustom name = case Map.lookup name tools of
        Just Custom -> True
        _ -> False
    zero = 0 :: Int
    saying after made =
        let (next, written) = List.mapAccumL (\number (name, fields) -> (number + 1, Event.render Event{name, body = typed name (("sequence_number" .= number) : fields)})) after.sequenceNumber made
         in pure (events tools created after{sequenceNumber = next}, written)
