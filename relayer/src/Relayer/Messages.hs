-- | A request of the Messages API, as far as relayer takes it: the conversation, the tools it may call, how hard it should think and how much it may write. Fields the CLIs can't honour (@temperature@, @stop_sequences@…) are not read.
--
-- Meant to be imported qualified, as @Messages@.
module Relayer.Messages (
    Request (..),
    Message (..),
    Role (..),
    Block (..),
    isCall,
    Status (..),
    Tool (..),
    Thinking (..),
    Display (..),
    Effort (..),
    effortName,
    blockValue,
    messageValue,
    toolValue,
) where

import Control.Monad (unless, when)
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.Char qualified as Char
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text

-- | A request to answer: the last message is the user's.
data Request = Request
    { model :: Text
    , system :: Text
    , messages :: [Message]
    , tools :: [Tool]
    , wait :: Maybe Aeson.Value
    -- ^ The API's own wait tool, as the client declares it. With it, a call may have a 'Running' result and a later one.
    , thinking :: Thinking
    , display :: Display
    , effort :: Maybe Effort
    , maxTokens :: Maybe Int
    , stream :: Bool
    }
    deriving (Eq, Show)

-- | Who says a message.
data Role = User | Assistant
    deriving (Eq, Show)

-- | A message: its blocks, a string content being one text block.
data Message = Message {role :: Role, content :: [Block]}
    deriving (Eq, Show)

-- | A part of a message.
data Block
    = TextBlock Text
    | -- | The text and the signature that proves the API wrote it.
      ThinkingBlock Text Text
    | RedactedThinkingBlock Text
    | ToolUseBlock {callID :: Text, name :: Text, input :: Aeson.Value}
    | -- | The blocks are text or images.
      ToolResultBlock {callID :: Text, output :: [Block], status :: Status}
    | -- | An image's @source@ object.
      ImageBlock Aeson.Value
    | -- | Sound, a video or a PDF, as a block of relayer's own (@file@): the API has none for the first two. Only Antigravity's models take it, a detailed video in the high resolution that Gemini needs for small text.
      FileBlock {mediaType :: Text, base64 :: Text, detailed :: Bool}
    deriving (Eq, Show)

-- | Whether it is a call of a tool.
isCall :: Block -> Bool
isCall = \case
    ToolUseBlock{} -> True
    _ -> False

-- | How a tool call stands with a result of it. A call that is running has another result later in the conversation.
data Status = Running | Completed | Failed
    deriving (Eq, Show)

-- | A tool the model may call, which the client runs.
data Tool = Tool {name :: Text, description :: Text, schema :: Aeson.Value}
    deriving (Eq, Show)

-- | What the request says about thinking; only a budget or none is something the CLI can be told.
data Thinking = ThinkingDefault | ThinkingDisabled | ThinkingBudget Int
    deriving (Eq, Show)

-- | What a thinking block says of the thinking: a summary, once it is done, or a line for each step of it, as it goes on.
data Display = Summarized | Titles
    deriving (Eq, Show)

-- | How much effort the model puts into the answer.
data Effort = Low | Medium | High | XHigh | Max
    deriving (Eq, Show, Enum, Bounded)

-- | The effort as the API and the CLI spell it.
effortName :: Effort -> Text
effortName = Text.map Char.toLower . Text.pack . show

instance Aeson.FromJSON Effort where
    parseJSON = Aeson.withText "effort" \named ->
        maybe (fail ("unknown effort " <> Text.unpack named)) pure (Foldable.find ((== named) . effortName) [minBound .. maxBound])

instance Aeson.FromJSON Request where
    parseJSON = Aeson.withObject "request" \object -> do
        model <- object .: "model"
        system <- object .:? "system" >>= maybe (pure "") systemText
        messages <- object .: "messages"
        when (null messages) (fail "messages is empty")
        unless ((last messages).role == User) (fail "the last message must be the user's")
        declared <- object .:? "tools" .!= []
        let (waits, custom) = List.partition isWait declared
            wait = Maybe.listToMaybe waits
        tools <- traverse Aeson.parseJSON custom
        thinking <- object .:? "thinking" >>= maybe (pure ThinkingDefault) thinkingOf
        display <- object .:? "thinking" >>= maybe (pure Summarized) displayOf
        effort <- object .:? "output_config" >>= maybe (pure Nothing) (Aeson.withObject "output_config" (.:? "effort"))
        maxTokens <- object .:? "max_tokens"
        stream <- object .:? "stream" .!= False
        pure Request{..}
      where
        isWait = \case
            Aeson.Object tool | Just (Aeson.String kind) <- Aeson.KeyMap.lookup "type" tool -> "wait_" `Text.isPrefixOf` kind
            _ -> False
        systemText = \case
            Aeson.String text -> pure text
            blocks -> Text.intercalate "\n\n" <$> Aeson.withArray "system" (traverse textOf . Foldable.toList) blocks
        textOf = Aeson.withObject "system block" \block -> block .: "text"
        thinkingOf = Aeson.withObject "thinking" \object ->
            object .: "type" >>= \case
                "disabled" -> pure ThinkingDisabled
                "enabled" -> ThinkingBudget <$> object .: "budget_tokens"
                "adaptive" -> pure ThinkingDefault
                other -> fail ("unknown thinking type " <> Text.unpack other)
        displayOf = Aeson.withObject "thinking" \object -> (\asked -> if asked == Just ("titles" :: Text) then Titles else Summarized) <$> object .:? "display"

instance Aeson.FromJSON Message where
    parseJSON = Aeson.withObject "message" \object -> do
        role <-
            object .: "role" >>= \case
                "user" -> pure User
                "assistant" -> pure Assistant
                other -> fail ("unknown role " <> Text.unpack other)
        content <- object .: "content" >>= blocksOf
        pure Message{..}

instance Aeson.FromJSON Tool where
    parseJSON = Aeson.withObject "tool" \object ->
        Tool <$> object .: "name" <*> object .:? "description" .!= "" <*> object .:? "input_schema" .!= Aeson.object ["type" .= ("object" :: Text)]

blocksOf :: Aeson.Value -> Aeson.Types.Parser [Block]
blocksOf = \case
    Aeson.String text -> pure [TextBlock text]
    blocks -> Aeson.withArray "content" (traverse Aeson.parseJSON . Foldable.toList) blocks

instance Aeson.FromJSON Block where
    parseJSON = Aeson.withObject "content block" \object ->
        object .: "type" >>= \case
            "text" -> TextBlock <$> object .: "text"
            "thinking" -> ThinkingBlock <$> object .: "thinking" <*> object .: "signature"
            "redacted_thinking" -> RedactedThinkingBlock <$> object .: "data"
            "tool_use" -> ToolUseBlock <$> object .: "id" <*> object .: "name" <*> object .: "input"
            "tool_result" -> ToolResultBlock <$> object .: "tool_use_id" <*> (object .:? "content" .!= Aeson.String "" >>= blocksOf) <*> (object .:? "status" >>= maybe ((\failed -> if failed then Failed else Completed) <$> object .:? "is_error" .!= False) statusOf)
            "image" -> ImageBlock <$> object .: "source"
            "file" -> object .: "source" >>= \source -> FileBlock <$> source .: "media_type" <*> source .: "data" <*> ((== Just ("high" :: Text)) <$> object .:? "media_resolution")
            other -> fail ("unsupported content block type " <> Text.unpack other)
      where
        statusOf = \case
            "running" -> pure Running
            "completed" -> pure Completed
            "failed" -> pure Failed
            other -> fail ("unknown status " <> Text.unpack other)

-- | The block as the API writes it, which leaves out an error flag that is false, as Claude Code does.
blockValue :: Block -> Aeson.Value
blockValue = \case
    TextBlock text -> Aeson.object ["type" .= ("text" :: Text), "text" .= text]
    ThinkingBlock text signature -> Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= text, "signature" .= signature]
    RedactedThinkingBlock encrypted -> Aeson.object ["type" .= ("redacted_thinking" :: Text), "data" .= encrypted]
    ToolUseBlock{callID, name, input} -> Aeson.object ["type" .= ("tool_use" :: Text), "id" .= callID, "name" .= name, "input" .= input]
    ToolResultBlock{callID, output, status} -> Aeson.object (["type" .= ("tool_result" :: Text), "tool_use_id" .= callID, "content" .= map blockValue output] <> ["is_error" .= True | status == Failed] <> ["status" .= ("running" :: Text) | status == Running])
    ImageBlock source -> Aeson.object ["type" .= ("image" :: Text), "source" .= source]
    FileBlock{mediaType, base64, detailed} -> Aeson.object (["type" .= ("file" :: Text), "source" .= Aeson.object ["type" .= ("base64" :: Text), "media_type" .= mediaType, "data" .= base64]] <> ["media_resolution" .= ("high" :: Text) | detailed])

-- | The message as the API writes it.
messageValue :: Message -> Aeson.Value
messageValue Message{role, content} =
    Aeson.object ["role" .= (case role of User -> "user"; Assistant -> "assistant" :: Text), "content" .= map blockValue content]

-- | The tool as the API declares it.
toolValue :: Tool -> Aeson.Value
toolValue Tool{name, description, schema} = Aeson.object ["name" .= name, "description" .= description, "input_schema" .= schema]
