-- | What a conversation with a model is made of, as the ledger would say it: each message is one thing said, called or answered, and how a protocol lays them out is its renderer's business.
--
-- Meant to be imported qualified, as @Message@.
module Merkavah.Inference.Message (
    Message (..),
    Coming (..),
    Part (..),
    Rich,
    inWords,
    fileInWords,
    isSound,
    Call (..),
    Result (..),
    CallID (..),
    Thought (..),
    ThoughtForm (..),
) where

import Codec.Serialise (Serialise)
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.String (IsString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import GHC.Generics (Generic)
import Merkavah.AsJSON (AsJSON (..))

-- | A piece of rich text: words, or a file with its media type, which only a model that takes that kind of file is given (the renderer says in words which one it left out). Its JSON is a string, or an object, with the file in Base64.
data Part = Text Text | File {mediaType :: Text, content :: ByteString}
    deriving (Eq, Show, Generic, Serialise)

instance Aeson.ToJSON Part where
    toJSON = \case
        Text text -> Aeson.String text
        File{mediaType, content} -> Aeson.object ["mediaType" .= mediaType, "content" .= Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64 content)]

instance Aeson.FromJSON Part where
    parseJSON = \case
        Aeson.String text -> pure (Text text)
        other -> flip (Aeson.withObject "Part") other \fields -> do
            mediaType <- fields .: "mediaType"
            encoded <- fields .: "content"
            content <- either fail pure (Encoding.convertFromBase Encoding.Base64 (Text.Encoding.encodeUtf8 encoded))
            pure File{mediaType, content}

-- | Text with files in it.
type Rich = [Part]

-- | The words of it, with what it is where a file is.
inWords :: Rich -> Text
inWords = foldMap \case
    Text text -> text
    File{mediaType} -> "[" <> mediaType <> "]"

-- | A file by what it is, its name and its bytes: @[image cat.png, 23 kB]@.
fileInWords :: Text -> Text -> Int -> Text
fileInWords what name size = "[" <> what <> " " <> name <> ", " <> Text.pack (show ((size + 999) `div` 1000)) <> " kB]"

isSound :: Part -> Bool
isSound = \case
    File{mediaType} -> "audio/" `Text.isPrefixOf` mediaType
    Text _ -> False

-- | Names a tool call, which its result repeats.
newtype CallID = CallID Text
    deriving (Eq, Ord, Show, Generic)
    deriving (IsString, Aeson.ToJSON, Aeson.FromJSON, Serialise) via Text

-- | A tool the model asked for.
data Call = Call {callID :: CallID, tool :: Text, arguments :: Aeson.Value}
    deriving (Eq, Show, Generic, Aeson.ToJSON, Aeson.FromJSON)
    deriving (Serialise) via AsJSON Call

-- | What a tool answered; a failed one says so to the model.
data Result = Result {callID :: CallID, failed :: Bool, output :: Rich}
    deriving (Eq, Show, Generic, Aeson.ToJSON, Aeson.FromJSON, Serialise)

-- | How much of the thinking is in a 'Thought': all of it, a summary the API wrote, none of it (encrypted, only the signature to send back), or not known.
data ThoughtForm = Full | Summarised | Redacted | Unknown
    deriving (Eq, Show, Read, Enum, Bounded, Generic, Aeson.ToJSON, Aeson.FromJSON, Serialise)

-- | What the model thought before the message that follows, with the signature the API gave it, which it wants back while a turn's tool calls go on.
data Thought = Thought {text :: Text, form :: ThoughtForm, signature :: Maybe Text}
    deriving (Eq, Show, Generic, Aeson.ToJSON, Aeson.FromJSON, Serialise)

-- | One message of a conversation. A 'System' before any other message is the system prompt; a later one is the harness telling the model something. 'ToolCall's and 'ToolResult's are paired by their 'CallID', wherever the result stands after its call.
data Message
    = System Rich
    | User Rich
    | Assistant Rich
    | Thinking Thought
    | ToolCall Call
    | ToolResult Result
    | -- | The call runs on, and this is what the model is told for now.
      ToolRunning CallID Rich
    | -- | What a call that was said to be running came to.
      LateResult Result
    deriving (Eq, Show, Generic, Aeson.ToJSON, Aeson.FromJSON, Serialise)

-- | What comes of an answer while the model makes it: a title of what it is thinking about, or a message that it has finished.
data Coming = Title Text | Whole Message
    deriving (Eq, Show)
