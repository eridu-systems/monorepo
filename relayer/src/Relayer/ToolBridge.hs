-- | How a tool call of Claude Code reaches the client. Claude Code runs no tools of its own; the request's tools are those of an MCP server, @relayer mcp-shim@ (a process of Claude Code's, "Relayer.ToolShim"), which asks the server over a socket, a JSON line each way. The server holds the question until the client's next request carries the tool's result.
--
-- Meant to be imported qualified, as @ToolBridge@.
module Relayer.ToolBridge (
    Calls,
    newCalls,
    answerCall,
    closeCalls,
    socketPath,
    serve,
    Question (..),
    Answer (..),
    ask,
) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Functor ((<&>))
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Network.Socket qualified as Socket
import Relayer.Messages qualified as Messages
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.IO qualified as IO

-- | A session's tools, and the calls Claude Code has made of them that no result has answered yet.
data Calls = Calls
    { tools :: [Messages.Tool]
    , waiting :: STM.TVar [Waiting]
    , closed :: STM.TVar Bool
    }

data Waiting = Waiting {callID :: Maybe Text, name :: Text, arguments :: Aeson.Value, answer :: STM.TMVar Answer}

-- | What a session has to start with.
newCalls :: [Messages.Tool] -> IO Calls
newCalls tools = Calls tools <$> STM.newTVarIO [] <*> STM.newTVarIO False

-- | What the shim asks: the tools, or a call of one, which names the model's @tool_use@ when the CLI says which it is.
data Question = ListTools | CallTool {callID :: Maybe Text, name :: Text, arguments :: Aeson.Value}
    deriving (Eq, Show)

-- | What the server answers: the tools, a tool's result (its output and whether it failed), or why it can't.
data Answer = Tools [Messages.Tool] | Result [Messages.Block] Bool | Refused Text
    deriving (Eq, Show)

-- | Gives the result to the call of the @tool_use@ with that id, waiting for the CLI to make it, and gives up when the calls are closed. A CLI that doesn't say which @tool_use@ a call is (agy) has it found by the tool's name and the arguments, and when several calls are alike they are answered in the order they were made.
answerCall :: Calls -> Text -> Text -> Aeson.Value -> Answer -> IO ()
answerCall calls identifier name arguments answer = STM.atomically do
    held <- STM.readTVar calls.waiting
    case List.partition (\call -> maybe (call.name == name && call.arguments == arguments) (== identifier) call.callID) held of
        (call : more, others) -> STM.writeTVar calls.waiting (more <> others) >> STM.putTMVar call.answer answer
        ([], _) -> STM.readTVar calls.closed >>= \shut -> if shut then pure () else STM.retry

-- | Fails every call that waits, and every call yet to come.
closeCalls :: Calls -> IO ()
closeCalls calls = STM.atomically (STM.writeTVar calls.closed True)

question :: Calls -> Question -> IO Answer
question calls = \case
    ListTools -> pure (Tools calls.tools)
    CallTool{callID, name, arguments} -> do
        answer <- STM.newEmptyTMVarIO
        STM.atomically (STM.modifyTVar' calls.waiting (<> [Waiting{callID, name, arguments, answer}]))
        STM.atomically (STM.takeTMVar answer `STM.orElse` (STM.readTVar calls.closed >>= \shut -> if shut then pure (Refused "the session ended") else STM.retry))

-- | The socket that the tool shims of the sessions call the server on, in the state directory.
socketPath :: FilePath -> FilePath
socketPath stateDirectory = stateDirectory </> "bridge.sock"

-- | Answers the shims that connect to the socket, each of the session whose key it names, until it is cancelled. The last argument runs once the socket is listening.
serve :: FilePath -> (Text -> IO (Maybe Calls)) -> IO () -> IO ()
serve path find listening = do
    Directory.removePathForcibly path
    Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \listener -> do
        Socket.bind listener (Socket.SockAddrUnix path)
        Socket.listen listener 64
        listening
        Monad.forever do
            (connection, _) <- Socket.accept listener
            Monad.void (Async.async (handle connection))
  where
    handle connection = do
        stream <- Socket.socketToHandle connection IO.ReadWriteMode
        (`Exception.finally` IO.hClose stream) do
            line <- ByteString.Char8.hGetLine stream
            answer <- case Aeson.eitherDecodeStrict line >>= Aeson.Types.parseEither parseRequest of
                Left why -> pure (Refused (Text.pack why))
                Right (key, asked) -> find key >>= maybe (pure (Refused "no such session")) (`question` asked)
            ByteString.Char8.hPutStrLn stream (ByteString.Lazy.toStrict (Aeson.encode (answerValue answer)))
    parseRequest = Aeson.withObject "request" \object -> do
        key <- object .: "key"
        object .: "question" >>= \case
            "list" -> pure (key, ListTools)
            "call" -> (\callID name arguments -> (key, CallTool{callID, name, arguments})) <$> object .:? "id" <*> object .: "name" <*> object .: "arguments"
            other -> fail ("unknown question " <> Text.unpack other)

answerValue :: Answer -> Aeson.Value
answerValue = \case
    Tools tools -> Aeson.object ["tools" .= map Messages.toolValue tools]
    Result output isError -> Aeson.object ["content" .= map Messages.blockValue output, "isError" .= isError]
    Refused why -> Aeson.object ["error" .= why]

-- | Asks the server on the socket about the session of that key. A server that can't be asked refuses.
ask :: FilePath -> Text -> Question -> IO Answer
ask path key asked =
    Exception.try @IOError exchange <&> \case
        Left failure -> Refused (Text.pack (show failure))
        Right answer -> answer
  where
    exchange = Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \connection -> do
        Socket.connect connection (Socket.SockAddrUnix path)
        stream <- Socket.socketToHandle connection IO.ReadWriteMode
        ByteString.Char8.hPutStrLn stream (ByteString.Lazy.toStrict (Aeson.encode request))
        IO.hFlush stream
        line <- ByteString.Char8.hGetLine stream
        pure (either (Refused . Text.pack) id (Aeson.eitherDecodeStrict line >>= Aeson.Types.parseEither parseAnswer))
    request = Aeson.object case asked of
        ListTools -> ["key" .= key, "question" .= ("list" :: Text)]
        CallTool{callID, name, arguments} -> ["key" .= key, "question" .= ("call" :: Text), "id" .= callID, "name" .= name, "arguments" .= arguments]
    parseAnswer = Aeson.withObject "answer" \object ->
        object .:? "error" >>= \case
            Just why -> pure (Refused why)
            Nothing -> case asked of
                ListTools -> Tools <$> object .: "tools"
                CallTool{} -> Result <$> object .: "content" <*> object .: "isError"
