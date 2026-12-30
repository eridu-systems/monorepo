-- | A @claude@ process for a session, which speaks stream-json both ways ("Relayer.ClaudeCode.Stream") and lives until it is stopped.
--
-- The system prompt goes through a named pipe, the user's alone, which Claude Code reads as its @--system-prompt-file@: a system prompt may be hundreds of kilobytes, more than one argument may be (the kernel's @MAX_ARG_STRLEN@, 128 KiB), and an argument is in the process table for every user to read. The pipe is removed once Claude Code has opened it, so the system prompt is never on disk as a file of its own.
--
-- Meant to be imported qualified, as @Process@.
module Relayer.ClaudeCode.Process (
    Launch (..),
    Process,
    Item (..),
    launch,
    send,
    next,
    stop,
) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.Encoding.Error qualified as Text.Encoding.Error
import GHC.IO.Handle.FD qualified as GHC.IO.Handle.FD
import Relayer.ClaudeCode.Options qualified as Options
import Relayer.ClaudeCode.Stream qualified as Stream
import Relayer.Configuration (Configuration (..))
import Relayer.Messages qualified as Messages
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO qualified as IO
import System.IO.Temp qualified as Temp
import System.Posix.Files qualified as Files
import System.Process qualified as Process

-- | What a process is started with: the session's launch parameters, the name its tool shim gives the server, and the session of Claude Code's to resume, if there is one, which a fork resumes as a session of its own. A process that is @continuing@ answers the last message of the session it resumes, a user message of tool results, without being sent a message.
data Launch = Launch
    { configuration :: Configuration
    , model :: Text
    , systemPrompt :: Text
    , effort :: Maybe Messages.Effort
    , thinking :: Messages.Thinking
    , display :: Messages.Display
    , maxTokens :: Maybe Int
    , hasTools :: Bool
    , wait :: Maybe Aeson.Value
    , bridgeKey :: Text
    , resume :: Maybe Text
    , fork :: Bool
    , continuing :: Bool
    }

-- | A started process.
data Process = Process
    { input :: IO.Handle
    , handle :: Process.ProcessHandle
    , items :: STM.TQueue Item
    , ended :: STM.TVar (Maybe Text)
    , reader :: Async.Async ()
    }

-- | What the process gave: a line, or its end with the reason.
data Item = Line Stream.Output | Ended Text
    deriving (Eq, Show)

arguments :: Launch -> FilePath -> [String]
arguments launched systemPromptFile =
    [ "--print"
    , "--input-format=stream-json"
    , "--output-format=stream-json"
    , "--verbose"
    , "--model=" <> Text.unpack launched.model
    , "--system-prompt-file=" <> systemPromptFile
    , "--tools="
    , "--include-partial-messages"
    , "--thinking-display=" <> case launched.display of Messages.Summarized -> "summarized"; Messages.Titles -> "titles" -- without it, thoughts come with their signatures only
    , "--settings=" <> json Options.settings
    ]
        <> ["--effort=" <> Text.unpack (Messages.effortName effort) | Just effort <- [launched.effort]]
        <> hostTools
        <> ["--permission-prompts=none", "--setting-sources="]
        <> ["--resume=" <> Text.unpack session | Just session <- [launched.resume]]
        <> ["--fork-session" | launched.fork]
  where
    json = ByteString.Lazy.Char8.unpack . Aeson.encode
    hostTools
        | launched.hasTools = ["--mcp-config=" <> json mcpConfiguration, "--strict-mcp-config", "--allowed-tools=mcp__" <> Text.unpack Stream.mcpServerName]
        | otherwise = ["--strict-mcp-config"]
    (shim, shimArguments) = case launched.configuration.shimCommand of
        program : rest -> (program, rest)
        [] -> error "no shim command"
    mcpConfiguration =
        Aeson.object
            [ "mcpServers"
                .= Aeson.object
                    [ Aeson.Key.fromText Stream.mcpServerName
                        .= Aeson.object
                            [ "type" .= ("stdio" :: Text)
                            , "command" .= shim
                            , "args" .= (shimArguments <> [launched.configuration.bridge, Text.unpack launched.bridgeKey])
                            ]
                    ]
            ]

-- | Starts Claude Code. It throws if it can't be started.
launch :: Launch -> IO Process
launch launched = do
    inherited <- Environment.getEnvironment
    token <- traverse (fmap (Text.unpack . Text.strip . Text.Encoding.decodeUtf8Lenient) . ByteString.readFile) launched.configuration.oauthTokenFile
    Directory.createDirectoryIfMissing True (Options.workingDirectory launched.configuration.stateDirectory)
    Directory.createDirectoryIfMissing True (Options.configurationDirectory launched.configuration.stateDirectory)
    (directory, offered) <- offerSystemPrompt launched.systemPrompt
    let environment = Options.environment inherited token launched.configuration.stateDirectory launched.thinking launched.display launched.maxTokens launched.wait launched.continuing
        command =
            (Process.proc launched.configuration.claude (arguments launched (systemPromptPath directory)))
                { Process.cwd = Just (Options.workingDirectory launched.configuration.stateDirectory)
                , Process.env = Just (Map.toList environment)
                , Process.std_in = Process.CreatePipe
                , Process.std_out = Process.CreatePipe
                , Process.std_err = Process.CreatePipe
                , Process.close_fds = True
                }
    Exception.try @Exception.SomeException (Process.createProcess command) >>= \case
        Right (Just inputHandle, Just outputHandle, Just errorHandle, handle) -> do
            mapM_ (`IO.hSetBuffering` IO.LineBuffering) [inputHandle, outputHandle]
            items <- STM.newTQueueIO
            ended <- STM.newTVarIO Nothing
            reader <- Async.async (readItems items outputHandle errorHandle handle `Exception.finally` withdrawSystemPrompt directory offered)
            pure Process{input = inputHandle, handle, items, ended, reader}
        Right _ -> withdrawSystemPrompt directory offered >> ioError (userError "claude's standard streams weren't piped")
        Left failure -> withdrawSystemPrompt directory offered >> Exception.throwIO failure

readItems :: STM.TQueue Item -> IO.Handle -> IO.Handle -> Process.ProcessHandle -> IO ()
readItems items output errors handle = do
    errorTail <- STM.newTVarIO ByteString.empty
    Async.withAsync (collectTail errors errorTail) \collector -> do
        failure <- readLines
        Monad.forM_ failure \_ -> Process.terminateProcess handle
        exit <- Process.waitForProcess handle
        _ <- Async.waitCatch collector
        stderrTail <- Text.strip . Text.Encoding.decodeUtf8With Text.Encoding.Error.lenientDecode <$> STM.readTVarIO errorTail
        STM.atomically . STM.writeTQueue items . Ended $
            Maybe.fromMaybe ("claude exited with " <> Text.pack (show exit) <> (if Text.null stderrTail then "" else ": " <> stderrTail)) failure
  where
    readLines =
        Exception.try @IOError (ByteString.Char8.hGetLine output) >>= \case
            Left _ -> pure Nothing
            Right line -> case Stream.readOutputLine line of
                Left why -> pure (Just ("claude wrote a line that isn't one of its messages: " <> why))
                Right message -> STM.atomically (STM.writeTQueue items (Line message)) >> readLines

collectTail :: IO.Handle -> STM.TVar ByteString.ByteString -> IO ()
collectTail handle kept =
    Exception.try @IOError (ByteString.hGetSome handle 4096) >>= \case
        Right chunk | not (ByteString.null chunk) -> STM.atomically (STM.modifyTVar' kept (ByteString.takeEnd 4096 . (<> chunk))) >> collectTail handle kept
        _ -> pure ()

-- | Gives the process a user message. It throws if the process has ended.
send :: Process -> [Messages.Block] -> IO ()
send process blocks = ByteString.Char8.hPutStrLn process.input (Stream.encodeUserMessage blocks) >> IO.hFlush process.input

-- | The next thing the process gave, waiting for it; after its end, the end every time.
next :: Process -> IO Item
next process = STM.atomically do
    STM.readTVar process.ended >>= \case
        Just reason -> pure (Ended reason)
        Nothing ->
            STM.readTQueue process.items >>= \case
                Ended reason -> Ended reason <$ STM.writeTVar process.ended (Just reason)
                item -> pure item

-- | Ends the process and waits until it is gone.
stop :: Process -> IO ()
stop process = do
    Process.terminateProcess process.handle
    Async.wait process.reader
    Monad.void (Exception.try @IOError (IO.hClose process.input))

offerSystemPrompt :: Text -> IO (FilePath, Async.Async ())
offerSystemPrompt systemPrompt = do
    temporary <- Directory.getTemporaryDirectory
    directory <- Temp.createTempDirectory temporary "relayer-system-prompt"
    flip Exception.onException (Directory.removeDirectoryRecursive directory) do
        Files.createNamedPipe (systemPromptPath directory) (Files.ownerReadMode `Files.unionFileModes` Files.ownerWriteMode)
        offered <- Async.async $
            Exception.bracket (GHC.IO.Handle.FD.openFileBlocking (systemPromptPath directory) IO.WriteMode) IO.hClose \handle -> do
                Directory.removeDirectoryRecursive directory
                ByteString.hPut handle (Text.Encoding.encodeUtf8 systemPrompt)
        pure (directory, offered)

systemPromptPath :: FilePath -> FilePath
systemPromptPath directory = directory </> "system-prompt"

withdrawSystemPrompt :: FilePath -> Async.Async () -> IO ()
withdrawSystemPrompt directory offered = do
    Async.cancel offered
    Monad.void (Exception.try @IOError (Directory.removeDirectoryRecursive directory))
