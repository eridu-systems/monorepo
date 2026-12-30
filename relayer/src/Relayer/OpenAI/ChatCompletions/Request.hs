-- | A request of the Messages API as one of OpenAI's Chat Completions API.
--
-- A call has one result there, so the late result of a call that was said to be running is a message of the user's.
--
-- Meant to be imported qualified, as @Request@.
module Relayer.OpenAI.ChatCompletions.Request (
    body,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages
import Relayer.OpenAI.API (typed)
import Relayer.OpenAI.API qualified as API

-- | The body of the request.
body :: Messages.Request -> Aeson.Value
body request =
    Aeson.object $
        [ "model" .= request.model
        , "messages" .= ([said "system" (Aeson.String request.system) [] | not (Text.null request.system)] <> concat (snd (List.mapAccumL messages Set.empty request.messages)))
        , "stream" .= True
        , "stream_options" .= Aeson.object ["include_usage" .= True]
        ]
            <> ["tools" .= [typed "function" ["function" .= Aeson.object ["name" .= name, "description" .= description, "parameters" .= schema]] | Messages.Tool{name, description, schema} <- request.tools] | not (null request.tools)]
            <> ["reasoning_effort" .= Messages.effortName effort | Just effort <- [request.effort]]
            <> ["max_tokens" .= most | Just most <- [request.maxTokens]]
            <> ["temperature" .= temperature | Just temperature <- [request.temperature]]
            <> ["top_p" .= topP | Just topP <- [request.topP]]
            <> ["stop" .= request.stopSequences | not (null request.stopSequences)]
            <> ["tool_choice" .= chosen choice | Just choice <- [request.toolChoice]]
            <> ["parallel_tool_calls" .= False | request.oneCall]
            <> ["response_format" .= API.formatOf (\schema -> typed "json_schema" ["json_schema" .= Aeson.object schema]) format | Just format <- [request.format]]
  where
    chosen = \case
        Messages.AutoTool -> "auto"
        Messages.AnyTool -> "required"
        Messages.NoTool -> "none"
        Messages.NamedTool name -> typed "function" ["function" .= Aeson.object ["name" .= name]]

said :: Text -> Aeson.Value -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
said role content fields = Aeson.object (["role" .= role, "content" .= content] <> fields)

-- | The messages that a message is, given the calls that have a result already, and those that have one after it.
messages :: Set.Set Text -> Messages.Message -> (Set.Set Text, [Aeson.Value])
messages answered Messages.Message{role, content} = case role of
    Messages.Assistant -> (answered, [assistant content | not (null content)])
    Messages.User ->
        let (after, parts) = List.mapAccumL asked answered content
            (results, spoken) = (concatMap fst parts, concatMap snd parts)
         in (after, results <> [said "user" (Aeson.toJSON spoken) [] | not (null spoken)])

-- | The result that a block of the user's is, and what it says beside the results.
asked :: Set.Set Text -> Messages.Block -> (Set.Set Text, ([Aeson.Value], [Aeson.Value]))
asked answered = \case
    Messages.ToolResultBlock{callID, output}
        | callID `Set.member` answered -> (answered, ([], textPart ("The result of the call " <> callID <> ":") : Maybe.mapMaybe part output))
        | otherwise -> (Set.insert callID answered, ([said "tool" (Aeson.String (Text.intercalate "\n" [text | Messages.TextBlock text <- output])) ["tool_call_id" .= callID]], Maybe.mapMaybe part [block | block <- output, not (isText block)]))
    block -> (answered, ([], Maybe.maybeToList (part block)))
  where
    isText = \case
        Messages.TextBlock _ -> True
        _ -> False

part :: Messages.Block -> Maybe Aeson.Value
part = \case
    Messages.TextBlock text -> Just (textPart text)
    Messages.ImageBlock (Aeson.Object source)
        | Just (Aeson.String url) <- Aeson.KeyMap.lookup "url" source -> Just (image url)
        | Just (Aeson.String mediaType) <- Aeson.KeyMap.lookup "media_type" source, Just (Aeson.String base64) <- Aeson.KeyMap.lookup "data" source -> Just (image (dataURL mediaType base64))
    Messages.FileBlock{mediaType, base64}
        | Just format <- Text.stripPrefix "audio/" mediaType -> Just (typed "input_audio" ["input_audio" .= Aeson.object ["data" .= base64, "format" .= format]])
        | otherwise -> Just (typed "file" ["file" .= Aeson.object ["filename" .= ("file" :: Text), "file_data" .= dataURL mediaType base64]])
    _ -> Nothing
  where
    image url = typed "image_url" ["image_url" .= Aeson.object ["url" .= url]]
    dataURL mediaType base64 = "data:" <> mediaType <> ";base64," <> base64

textPart :: Text -> Aeson.Value
textPart text = typed "text" ["text" .= text]

-- | An answer, with the thinking that such an API gave.
assistant :: [Messages.Block] -> Aeson.Value
assistant content =
    said "assistant" (if Text.null text then Aeson.Null else Aeson.String text) $
        ["reasoning_content" .= thinking | not (Text.null thinking)]
            <> ["tool_calls" .= calls | not (null calls)]
  where
    text = Text.concat [words' | Messages.TextBlock words' <- content]
    thinking = Text.concat [thought | Messages.ThinkingBlock thought "" <- content]
    calls = [typed "function" ["id" .= callID, "function" .= Aeson.object ["name" .= name, "arguments" .= Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode input))]] | Messages.ToolUseBlock{callID, name, input} <- content]
