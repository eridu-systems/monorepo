-- | A request of the Messages API as one of OpenAI's Responses API, whole each time, as OpenAI keeps nothing of it.
--
-- The history has to be the same in every request of a conversation: the prompt cache ends at a change, and OpenAI drops the reasoning that follows one. An answer is therefore made again from its blocks alone, a reasoning item being the signature of its @thinking@ block.
--
-- OpenAI takes two outputs of one call, so what a call that is running says for now and its late result are one each, and there is no wait tool to declare.
--
-- Meant to be imported qualified, as @Request@.
module Relayer.OpenAI.Responses.Request (
    body,
    keyBody,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages
import Relayer.OpenAI.API (typed)
import Relayer.OpenAI.API qualified as API
import Relayer.OpenAI.Responses.Sounds qualified as Sounds
import Relayer.Prefix qualified as Prefix

-- | The body of the request, for a ChatGPT plan.
body :: Messages.Request -> Aeson.Value
body request = Aeson.object (reasoning request : shared request)

-- | The body of the request, for a key: with the settings that a plan refuses, and with reasoning only if an effort is asked for, as not every model has it.
keyBody :: Messages.Request -> Aeson.Value
keyBody request =
    Aeson.object $
        shared request
            <> [reasoning request | Maybe.isJust request.effort]
            <> ["max_output_tokens" .= most | Just most <- [request.maxTokens]]
            <> ["temperature" .= temperature | Just temperature <- [request.temperature]]
            <> ["top_p" .= topP | Just topP <- [request.topP]]
            <> ["tool_choice" .= chosen choice | Just choice <- [request.toolChoice]]
            <> ["parallel_tool_calls" .= False | request.oneCall]
            <> ["text" .= Aeson.object ["format" .= API.formatOf (\schema -> typed "json_schema" schema) format] | Just format <- [request.format]]
  where
    chosen = \case
        Messages.AutoTool -> "auto"
        Messages.AnyTool -> "required"
        Messages.NoTool -> "none"
        Messages.NamedTool name -> typed "function" ["name" .= name]

reasoning :: Messages.Request -> Aeson.Types.Pair
reasoning request = "reasoning" .= Aeson.object (("summary" .= ("auto" :: Text)) : ["effort" .= Messages.effortName effort | Just effort <- [request.effort]])

shared :: Messages.Request -> [Aeson.Types.Pair]
shared request =
    [ "model" .= request.model
    , "input" .= ([message "developer" [inputText request.system] | not (Text.null request.system)] <> concatMap items (Sounds.fitted request.messages))
    , "tools" .= map tool request.tools
    , "store" .= False
    , "stream" .= True
    , "include" .= ["reasoning.encrypted_content" :: Text]
    ]
        <> ["prompt_cache_key" .= conversation | Just conversation <- [Prefix.conversation request]]

tool :: Messages.Tool -> Aeson.Value
tool Messages.Tool{name, description, schema} = typed "function" ["name" .= name, "description" .= description, "parameters" .= schema, "strict" .= False]

items :: Messages.Message -> [Aeson.Value]
items Messages.Message{role, content} = case role of
    Messages.User -> concatMap asked (NonEmpty.groupBy (\one other -> not (isResult one || isResult other)) content)
    Messages.Assistant -> answered content
  where
    isResult = \case
        Messages.ToolResultBlock{} -> True
        _ -> False
    asked = \case
        Messages.ToolResultBlock{callID, output} NonEmpty.:| _ -> [typed "function_call_output" ["call_id" .= callID, "output" .= Maybe.mapMaybe input output]]
        blocks -> [message "user" (Maybe.mapMaybe input (NonEmpty.toList blocks))]

message :: Text -> [Aeson.Value] -> Aeson.Value
message role content = typed "message" ["role" .= role, "content" .= content]

input :: Messages.Block -> Maybe Aeson.Value
input = \case
    Messages.TextBlock text -> Just (inputText text)
    Messages.ImageBlock (Aeson.Object source)
        | Just (Aeson.String url) <- field "url" -> Just (image url)
        | Just (Aeson.String mediaType) <- field "media_type", Just (Aeson.String base64) <- field "data" -> Just (image (dataURL mediaType base64))
      where
        field name = Aeson.KeyMap.lookup name source
    Messages.FileBlock{mediaType, base64}
        | "audio/" `Text.isPrefixOf` mediaType -> Just (typed "input_audio" ["audio_url" .= dataURL mediaType base64])
        | otherwise -> Just (typed "input_file" ["filename" .= ("file" :: Text), "file_data" .= dataURL mediaType base64])
    _ -> Nothing
  where
    image url = typed "input_image" ["image_url" .= url]
    dataURL mediaType base64 = "data:" <> mediaType <> ";base64," <> base64

inputText :: Text -> Aeson.Value
inputText text = typed "input_text" ["text" .= text]

-- | The items of an answer. A text is the answer's last word (@final_answer@) if nothing follows it, and commentary otherwise.
answered :: [Messages.Block] -> [Aeson.Value]
answered = \case
    [] -> []
    -- Another vendor's signature isn't JSON.
    Messages.ThinkingBlock _ signature : rest -> maybe id (:) (Aeson.decodeStrict (Text.Encoding.encodeUtf8 signature)) (answered rest)
    Messages.TextBlock text : rest -> typed "message" ["role" .= ("assistant" :: Text), "status" .= ("completed" :: Text), "phase" .= (if any speaks rest then "commentary" else "final_answer" :: Text), "content" .= [typed "output_text" ["text" .= text]]] : answered rest
    Messages.ToolUseBlock{callID, name, input = arguments} : rest -> typed "function_call" ["call_id" .= callID, "name" .= name, "arguments" .= Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode arguments)), "status" .= ("completed" :: Text)] : answered rest
    _ : rest -> answered rest
  where
    speaks = \case
        Messages.TextBlock _ -> True
        Messages.ToolUseBlock{} -> True
        _ -> False
