-- | What MCP's content blocks are, in a tool's answer and in what a server pushes.
module Merkavah.MCP.Content (Content (..), contentIn, inWords) where

import Codec.Serialise (Serialise)
import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import GHC.Generics (Generic)
import Merkavah.Inference (fileInWords)

data Content
    = Words Text
    | -- | A picture, a sound or another file, and its media type. What isn't a picture is shown as a line that says what it is.
      File Text ByteString
    | -- | The name and the address of something that the server didn't send.
      Link Text Text
    deriving (Eq, Show, Generic, Serialise)

-- | The blocks in the object's @content@.
contentIn :: Object -> [Content]
contentIn object = case KeyMap.lookup "content" object of
    Just (Array blocks) -> map block (toList blocks)
    _ -> []

block :: Value -> Content
block = \case
    Object fields -> case string "type" fields of
        "text" -> Words (string "text" fields)
        "resource" | Just (Object resource) <- KeyMap.lookup "resource" fields -> case KeyMap.lookup "text" resource of
            Just (String text) -> Words text
            _ -> file (string "blob" resource) (string "mimeType" resource)
        "resource_link" -> Link (string "name" fields) (string "uri" fields)
        kind
            | Just (String encoded) <- KeyMap.lookup "data" fields -> file encoded (string "mimeType" fields)
            | otherwise -> Words ("(something of the type " <> kind <> ")")
    _ -> Words "(something that isn't content)"
  where
    string key fields = case KeyMap.lookup key fields of
        Just (String text) -> text
        _ -> ""
    file encoded mediaType = File (if mediaType == "" then "application/octet-stream" else mediaType) (fromMaybe "" (either (const Nothing) Just (Encoding.convertFromBase Encoding.Base64 (encodeUtf8 encoded))))

inWords :: Content -> Text
inWords = \case
    Words text -> text
    File mediaType bytes -> fileInWords "file" mediaType (ByteString.length bytes)
    Link name address -> "[" <> name <> "](" <> address <> ")"
