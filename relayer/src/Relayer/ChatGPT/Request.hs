-- | A request of the Messages API as one of OpenAI's Responses API, whole each time, as OpenAI keeps nothing of it.
--
-- The history has to be the same in every request of a conversation: the prompt cache ends at a change, and OpenAI drops the reasoning that follows one. An answer is therefore made again from its blocks alone, a reasoning item being the signature of its @thinking@ block.
--
-- OpenAI takes two outputs of one call, so what a call that is running says for now and its late result are one each, and there is no wait tool to declare.
--
-- Meant to be imported qualified, as @Request@.
module Relayer.ChatGPT.Request (
    body,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages

-- | The body of the request.
body :: Messages.Request -> Aeson.Value
body request =
    Aeson.object
        [ "model" .= request.model
        , "input" .= ([message "developer" [inputText request.system] | not (Text.null request.system)] <> concatMap items request.messages)
        , "tools" .= map tool request.tools
        , "reasoning" .= Aeson.object (("summary" .= ("auto" :: Text)) : ["effort" .= Messages.effortName effort | Just effort <- [request.effort]])
        , "store" .= False
        , "stream" .= True
        ]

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
    Messages.FileBlock{mediaType, base64} -> Just (typed "input_file" ["filename" .= ("file" :: Text), "file_data" .= dataURL mediaType base64])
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

typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
typed kind fields = Aeson.object (("type" .= kind) : fields)
