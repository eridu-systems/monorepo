-- | The Antigravity CLI's Agent Client Protocol, which @agy acp@ serves on its standard input and output as JSON-RPC, a message to a line. relayer is its client, with no capabilities, so the CLI asks nothing of it but permission for a tool.
--
-- A model step that calls several tools is run by the CLI one call at a time: the next @tool_call@ comes once the previous call has returned, so the step's other calls are read from the transcript ("Relayer.Antigravity.Transcript") when the first is said.
--
-- Meant to be imported qualified, as @Acp@.
module Relayer.Antigravity.Acp (
    serverName,
    agentName,
    qualifiedName,
    Request (..),
    Shim (..),
    Image (..),
    encodeRequest,
    Incoming (..),
    Update (..),
    readIncoming,
    permissionAnswer,
    ownTool,
    unqualifiedName,
    readModels,
    readStopReason,
) where

import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Char qualified as Char
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text

-- | The MCP server of the session's tools, and the agent that the seeded conversation's record names.
serverName, agentName :: Text
serverName = "relayer"
agentName = "relayer"

toolPrefix :: Text
toolPrefix = "mcp_" <> serverName <> "_"

-- | A tool of the request as the CLI names it, which is how the model sees it.
qualifiedName :: Text -> Text
qualifiedName = (toolPrefix <>)

-- | The request's tool a CLI's tool is, if it is one.
unqualifiedName :: Text -> Maybe Text
unqualifiedName = Text.stripPrefix toolPrefix

-- | Whether the CLI's tool is one that the session's conversation gives the model: the request's tools, and the three that the CLI gives every agent, which it runs itself.
ownTool :: Text -> Bool
ownTool name = toolPrefix `Text.isPrefixOf` name || name `elem` ["list_resources", "read_resource", "manage_task"]

-- | The tool shim as the CLI starts it.
data Shim = Shim {command :: FilePath, arguments :: [String]}

-- | An image of a prompt: its MIME type and its bytes in base64.
data Image = Image {mimeType :: Text, base64 :: Text}

-- | What relayer asks of the CLI; each is a JSON-RPC request with an id of relayer's counting.
data Request
    = Initialize
    | -- | By the method of the credential the CLI lists (@gemini-api-key@), for a CLI that has none of its own.
      Authenticate Text
    | -- | Resumes the conversation, which the CLI answers with its history as updates, before the response.
      LoadSession {sessionID :: Text, workingDirectory :: FilePath, shim :: Shim}
    | SetModel {sessionID :: Text, modelSlug :: Text}
    | Prompt {sessionID :: Text, text :: Text, images :: [Image]}

-- | The request as a numbered line.
encodeRequest :: Int -> Request -> ByteString.ByteString
encodeRequest identifier request =
    ByteString.Lazy.toStrict . Aeson.encode $
        Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= identifier, "method" .= method, "params" .= parameters]
  where
    (method, parameters) = case request of
        Initialize -> ("initialize" :: Text, Aeson.object ["protocolVersion" .= (1 :: Int), "clientCapabilities" .= Aeson.object []])
        Authenticate methodID -> ("authenticate", Aeson.object ["methodId" .= methodID])
        LoadSession{sessionID, workingDirectory, shim} -> ("session/load", Aeson.object ["sessionId" .= sessionID, "cwd" .= workingDirectory, "mcpServers" .= [server shim]])
        SetModel{sessionID, modelSlug} -> ("session/set_model", Aeson.object ["sessionId" .= sessionID, "modelId" .= modelSlug])
        Prompt{sessionID, text, images} -> ("session/prompt", Aeson.object ["sessionId" .= sessionID, "prompt" .= (Aeson.object ["type" .= ("text" :: Text), "text" .= text] : map imageBlock images)])
    imageBlock Image{mimeType, base64} = Aeson.object ["type" .= ("image" :: Text), "data" .= base64, "mimeType" .= mimeType]
    server Shim{command, arguments} = Aeson.object ["name" .= serverName, "command" .= command, "args" .= arguments, "env" .= ([] :: [Aeson.Value])]

-- | A line of the CLI's output.
data Incoming
    = -- | The answer to the request with the id: its result, or the error's message.
      Response Int (Either Text Aeson.Value)
    | Updated Update
    | -- | A request of the CLI's, with the id it is answered by, and its parameters.
      Asked {identifier :: Aeson.Value, method :: Text, parameters :: Aeson.Value}
    deriving (Eq, Show)

-- | A progress update of a turn. A tool call carries the arguments the model gave.
data Update
    = MessageChunk Text
    | ThoughtChunk Text
    | ToolStarted {callID :: Text, name :: Text, arguments :: Aeson.Value, status :: Text}
    | -- | The CLI's own failure of the turn, which it writes as a message of the agent's: what follows @agent executor error:@, or with a Google login, the API's failure as @UNAVAILABLE (code 503): MESSAGE@.
      ExecutorError Text
    | -- | What relayer has no use for: the available commands, the title, a tool's progress, how full the context is.
      UnusedUpdate
    deriving (Eq, Show)

-- | What a line from the CLI says.
readIncoming :: ByteString.ByteString -> Either Text Incoming
readIncoming line = case Aeson.eitherDecodeStrict line >>= Aeson.Types.parseEither (Aeson.withObject "message" incoming) of
    Left why -> Left ("agy wrote a line that isn't an ACP message (" <> Text.pack why <> ")")
    Right message -> Right message

incoming :: Aeson.Object -> Aeson.Types.Parser Incoming
incoming object =
    object .:? "method" >>= \case
        Just "session/update" -> object .: "params" >>= Aeson.withObject "params" \parameters -> Updated <$> (parameters .: "update" >>= Aeson.withObject "update" update)
        Just method -> Asked <$> object .: "id" <*> pure method <*> object .:? "params" .!= Aeson.Null
        Nothing ->
            Response
                <$> object .: "id"
                <*> ( object .:? "error" >>= \case
                        Just failure -> Left <$> Aeson.withObject "error" (.: "message") failure
                        Nothing -> Right <$> object .: "result"
                    )

update :: Aeson.Object -> Aeson.Types.Parser Update
update object =
    object .: "sessionUpdate" >>= \case
        "agent_message_chunk" -> (\text -> maybe (MessageChunk text) ExecutorError (failure (Text.strip text))) <$> chunkText
        "agent_thought_chunk" -> ThoughtChunk <$> chunkText
        "tool_call" -> ToolStarted <$> object .: "toolCallId" <*> object .: "name" <*> object .:? "rawInput" .!= Aeson.Null <*> object .: "status"
        (_ :: Text) -> pure UnusedUpdate
  where
    chunkText = object .: "content" >>= Aeson.withObject "content" (.: "text")
    failure text = do
        said <- Text.stripPrefix "⚠ " text
        let (status, code) = Text.breakOn " (code " said
            ofAPI = not (Text.null status) && Text.all (\character -> Char.isAsciiUpper character || character == '_') status && not (Text.null code)
        Text.stripPrefix "agent executor error: " said <|> said <$ Monad.guard ofAPI

-- | The answer to the CLI's request of permission for a tool: the session's own tools may be used, any other, which ends the session, is denied.
permissionAnswer :: Aeson.Value -> Aeson.Value -> ByteString.ByteString
permissionAnswer identifier parameters =
    ByteString.Lazy.toStrict . Aeson.encode $
        Aeson.object
            [ "jsonrpc" .= ("2.0" :: Text)
            , "id" .= identifier
            , "result" .= Aeson.object ["outcome" .= Aeson.object ["outcome" .= ("selected" :: Text), "optionId" .= (if allowed then "allow" else "deny" :: Text)]]
            ]
  where
    allowed = either (const False) ownTool (Aeson.Types.parseEither (Aeson.withObject "request" \request -> request .: "toolCall" >>= Aeson.withObject "toolCall" (.: "name")) parameters)

-- | The slugs of the models that the account lists, of the result of a @session/load@; none if the CLI couldn't fetch them.
readModels :: Aeson.Value -> [Text]
readModels = Maybe.fromMaybe [] . Aeson.Types.parseMaybe (Aeson.withObject "result" \result -> result .: "models" >>= (.: "availableModels") >>= traverse (.: "modelId"))

-- | Why the model stopped, of the result of a @session/prompt@. The usage that the result has is the sum of all the turn's requests, not what the context holds.
readStopReason :: Aeson.Value -> Either Text Text
readStopReason = either (Left . Text.pack) Right . Aeson.Types.parseEither (Aeson.withObject "result" (.: "stopReason"))
