-- | A conversation as a session of Claude Code's, which it resumes. It is the file it keeps a session in, @projects/PROJECT/SESSION.jsonl@ of its configuration directory, with a line for each message, each naming the one before it. The file's format is the CLI's own and undocumented; this writes what resuming reads, as merkavah's @SessionFile@ does. The usage of an assistant message is zero, as the one it had describes another session's context.
--
-- The CLI sends a message to the model as the file has it, field by field in the file's order ("Relayer.ClaudeCode.Stream".userContent writes it as the CLI does).
--
-- Meant to be imported qualified, as @Transcript@.
module Relayer.ClaudeCode.Transcript (
    write,
    remove,
) where

import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Aeson.Encoding
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Char qualified as Char
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time qualified as Time
import Data.Traversable qualified as Traversable
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID.V4
import Relayer.ClaudeCode.Options qualified as Options
import Relayer.ClaudeCode.Stream qualified as Stream
import Relayer.Messages qualified as Messages
import System.Directory qualified as Directory
import System.FilePath ((<.>), (</>))

projectDirectory :: FilePath -> FilePath
projectDirectory stateDirectory = Options.configurationDirectory stateDirectory </> "projects" </> map mangled (Options.workingDirectory stateDirectory)
  where
    mangled character = if Char.isAscii character && Char.isAlphaNum character then character else '-'

-- | Writes the messages as a new session of the model's, and gives its id. A message without content (an empty response) is left out, as the CLI leaves it out of its own. A working directory whose name is longer than the CLI files projects under (200 characters) is an error.
write :: FilePath -> Text -> [Messages.Message] -> IO Text
write stateDirectory model messages = do
    Monad.when (length (Options.workingDirectory stateDirectory) > 200) (ioError (userError "the state directory's path is too long for Claude Code's project names"))
    sessionID <- uuid
    now <- Time.getCurrentTime
    (_, entries) <- Traversable.mapAccumM (entry sessionID now) Nothing (filter (not . null . (.content)) messages)
    Directory.createDirectoryIfMissing True (projectDirectory stateDirectory)
    ByteString.Lazy.writeFile (projectDirectory stateDirectory </> Text.unpack sessionID <.> "jsonl") (foldMap (\line -> Builder.toLazyByteString (Aeson.Encoding.fromEncoding line <> "\n")) entries)
    pure sessionID
  where
    entry sessionID now parent message = do
        lineID <- uuid
        messageID <- uuid
        let body = case message.role of
                Messages.User -> Aeson.Encoding.pairs ("role" .= ("user" :: Text) <> Aeson.Encoding.pair "content" (Stream.userContent message.content))
                Messages.Assistant -> Aeson.Encoding.pairs ("id" .= ("msg_" <> messageID) <> "type" .= ("message" :: Text) <> "role" .= ("assistant" :: Text) <> "model" .= model <> "content" .= (Messages.blockValue . qualified <$> message.content) <> "stop_reason" .= (if any isToolUse message.content then "tool_use" else "end_turn" :: Text) <> "stop_sequence" .= Aeson.Null <> "usage" .= Aeson.object ["input_tokens" .= (0 :: Int), "output_tokens" .= (0 :: Int)])
        pure (Just lineID, Aeson.Encoding.pairs ("parentUuid" .= parent <> "isSidechain" .= False <> "type" .= (case message.role of Messages.User -> "user"; Messages.Assistant -> "assistant" :: Text) <> Aeson.Encoding.pair "message" body <> "uuid" .= lineID <> "timestamp" .= now <> "sessionId" .= sessionID <> "cwd" .= Options.workingDirectory stateDirectory))
    qualified = \case
        Messages.ToolUseBlock{callID, name, input} -> Messages.ToolUseBlock{callID, name = Stream.qualifiedName name, input}
        block -> block
    isToolUse = \case
        Messages.ToolUseBlock{} -> True
        _ -> False

    uuid = UUID.toText <$> UUID.V4.nextRandom

-- | Removes the session's file, if it is there.
remove :: FilePath -> Text -> IO ()
remove stateDirectory sessionID = Directory.removePathForcibly (projectDirectory stateDirectory </> Text.unpack sessionID <.> "jsonl")
