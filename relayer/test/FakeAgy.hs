-- | A stand-in for the @agy@ executable, which the test executable runs as when it is started with @--fake-agy LOG@. It speaks the Agent Client Protocol as @agy acp@ does, starts the tool shim that @session/load@ names and lists its tools, and logs what it is given. It doesn't know the model @gemini-late@ the first time it is set. @--version@ answers with the version whose conversations relayer writes, or the one in the file @LOG.version@.
--
-- What it does is what the prompt says: @echo TEXT@, @think TEXT@ (a thought, then the text), @uncounted TEXT@ (without a record of the tokens), @count@ (the steps of the conversation it loaded and the prompts it has had), @tool NAME JSON | NAME JSON …@ (the step is in the transcript first, as the real CLI writes it; then the calls one after another, as it makes them, each asking permission first, then a reply with the results), @refuse@, @fail@, @die@ (exits at once, the first time only), @drift@ (text until it is stopped), @unknown@ (a call of a tool that the agent doesn't have) and @bad@ (a call that the CLI fails itself).
module FakeAgy (run) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.IORef qualified as IORef
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Database.SQLite.Simple qualified as SQLite
import Relayer.Antigravity.Protobuf qualified as Protobuf
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.IO qualified as IO
import System.Posix.Process qualified as Process
import System.Posix.Signals qualified as Signals
import System.Process qualified as Process

-- | Runs as the fake, given the log file and the arguments it was started with.
run :: FilePath -> [String] -> IO ()
run logFile arguments = do
    let logLine line = IO.withFile logFile IO.AppendMode (`IO.hPutStrLn` line)
    logLine ("ARGS " <> unwords arguments)
    case arguments of
        ["--version"] -> do
            let versionFile = logFile <> ".version"
            exists <- Directory.doesFileExist versionFile
            if exists then readFile versionFile >>= putStr else putStrLn "1.5.16"
        _ -> serve logFile logLine

serve :: FilePath -> (String -> IO ()) -> IO ()
serve logFile logLine = do
    home <- Environment.getEnv "HOME"
    pid <- Process.getProcessID
    sessionName <- IORef.newIORef ("fake-" <> show pid)
    _ <- Signals.installHandler Signals.sigTERM (Signals.Catch (IORef.readIORef sessionName >>= \name -> logLine ("TERMINATED " <> name) >> Concurrent.threadDelay 200000 >> Process.exitImmediately (Exit.ExitFailure 143))) Nothing
    IO.hSetBuffering IO.stdout IO.LineBuffering
    shimRef <- IORef.newIORef Nothing
    loadedSteps <- IORef.newIORef (0 :: Int)
    prompts <- IORef.newIORef (0 :: Int)
    counter <- IORef.newIORef (0 :: Int)
    refusedModel <- IORef.newIORef False
    let emit value = ByteString.Lazy.Char8.putStrLn (Aeson.encode value) >> IO.hFlush IO.stdout
        notify name fields = do
            session <- IORef.readIORef sessionName
            emit (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "method" .= ("session/update" :: Text), "params" .= Aeson.object ["sessionId" .= session, "update" .= Aeson.object (("sessionUpdate" .= (name :: Text)) : fields)]])
        answer identifier result = emit (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (identifier :: Aeson.Value), "result" .= (result :: Aeson.Value)])
        refuseWith identifier message = emit (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (identifier :: Aeson.Value), "error" .= Aeson.object ["code" .= (-32000 :: Int), "message" .= (message :: Text)]])
        chunk kind words' = notify kind ["content" .= Aeson.object ["type" .= ("text" :: Text), "text" .= (words' :: Text)]]
        say words' = mapM_ (chunk "agent_message_chunk") (chunks words')
        finish identifier reason = recordTokens 10 >> finishUncounted identifier reason
        -- The real CLI's usage is the sum over the prompt's requests.
        finishUncounted identifier reason = answer identifier (Aeson.object ["stopReason" .= (reason :: Text), "usage" .= Aeson.object ["inputTokens" .= (9999 :: Int), "cachedReadTokens" .= (9999 :: Int), "outputTokens" .= (9999 :: Int)]])
        recordTokens input = do
            session <- IORef.readIORef sessionName
            SQLite.withConnection (conversationFile session) \connection -> do
                SQLite.execute_ connection "PRAGMA busy_timeout = 5000"
                SQLite.execute connection "insert into gen_metadata (idx, data) select coalesce(max(idx) + 1, 0), ? from gen_metadata" (SQLite.Only (Protobuf.encode [Protobuf.Message 1 [Protobuf.Message 4 [Protobuf.Varint 2 input, Protobuf.Varint 3 7, Protobuf.Varint 5 30]]]))
        conversationFile session = home </> ".gemini" </> "antigravity-cli" </> "conversations" </> session <> ".db"
        startShim parameters = do
            let server = Aeson.Types.parseMaybe (Aeson.withObject "parameters" \object -> object Aeson..: "mcpServers" >>= \servers -> case servers of (first : _) -> Aeson.withObject "server" (\entry -> (,) <$> entry Aeson..: "command" <*> entry Aeson..: "args") first; [] -> fail "no server") parameters
            Monad.forM_ server \(command, shimArguments) -> do
                (Just toShim, Just fromShim, _, shim) <- Process.createProcess (Process.proc command shimArguments){Process.std_in = Process.CreatePipe, Process.std_out = Process.CreatePipe}
                IO.hSetBuffering toShim IO.LineBuffering
                let rpc :: Int -> Text -> Aeson.Value -> IO Aeson.Value
                    rpc identifier method body = do
                        ByteString.Lazy.Char8.hPutStrLn toShim (Aeson.encode (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= identifier, "method" .= method, "params" .= body]))
                        line <- ByteString.Char8.hGetLine fromShim
                        pure (Maybe.fromMaybe Aeson.Null (Aeson.decodeStrict line))
                _ <- rpc 1 "initialize" (Aeson.object ["protocolVersion" .= ("2025-06-18" :: Text)])
                listed <- rpc 2 "tools/list" (Aeson.object [])
                logLine ("TOOLS " <> Text.unpack (Text.intercalate "," (names listed)))
                IORef.writeIORef shimRef (Just (rpc, shim))
        readConversation session = do
            let path = conversationFile session
            exists <- Directory.doesFileExist path
            if exists
                then SQLite.withConnection path \connection -> do
                    [SQLite.Only count] <- SQLite.query_ connection "select count(*) from steps"
                    [SQLite.Only record] <- SQLite.query_ connection "select data from trajectory_metadata_blob where id = 'main'"
                    pure (count :: Int, Text.length (Text.Encoding.decodeUtf8Lenient (record :: ByteString.Char8.ByteString)))
                else pure (0, 0)
        callThrough name input = do
            Just (rpc, _) <- IORef.readIORef shimRef
            n <- IORef.atomicModifyIORef' counter (\count -> (count + 1, count))
            called <- rpc (10 + n) "tools/call" (Aeson.object ["name" .= name, "arguments" .= input])
            pure (Text.intercalate "\n" (textsOf called))
        awaitPermission identifier = do
            line <- ByteString.Char8.getLine
            logLine ("IN " <> ByteString.Char8.unpack line)
            Monad.unless (Aeson.decodeStrict line == Just (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (identifier :: Text), "result" .= Aeson.object ["outcome" .= Aeson.object ["outcome" .= ("selected" :: Text), "optionId" .= ("allow" :: Text)]]])) (awaitPermission identifier)
        argumentsOf input = case input of Aeson.Object object -> object; _ -> mempty
        recordStep planned = do
            session <- IORef.readIORef sessionName
            loaded <- IORef.readIORef loadedSteps
            count <- IORef.readIORef prompts
            let logs = home </> ".gemini" </> "antigravity-cli" </> "brain" </> session </> ".system_generated" </> "logs"
                encoded value = Aeson.String (Text.Encoding.decodeUtf8 (ByteString.Lazy.Char8.toStrict (Aeson.encode value)))
                call (name, input) = Aeson.object ["name" .= ("mcp_relayer_" <> name), "args" .= Aeson.Object (fmap encoded (argumentsOf input))]
            Directory.createDirectoryIfMissing True logs
            ByteString.Lazy.Char8.appendFile (logs </> "transcript.jsonl") (Aeson.encode (Aeson.object ["step_index" .= (loaded + 10 * count), "source" .= ("MODEL" :: Text), "type" .= ("PLANNER_RESPONSE" :: Text), "status" .= ("DONE" :: Text), "tool_calls" .= map call planned]) <> "\n")
        toolCall name input = do
            n <- IORef.atomicModifyIORef' counter (\count -> (count + 1, count))
            let callID = "call-" <> Text.pack (show n)
                permission = "permission-" <> Text.pack (show n)
                shown = Aeson.Object (argumentsOf input)
                details status = ["toolCallId" .= callID, "name" .= ("mcp_relayer_" <> name), "args" .= shown, "status" .= (status :: Text), "kind" .= ("other" :: Text), "rawInput" .= shown]
            notify "usage_update" ["used" .= (1000 + n), "size" .= (1048576 :: Int)]
            notify "tool_call" (details "in_progress")
            emit (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= permission, "method" .= ("session/request_permission" :: Text), "params" .= Aeson.object ["sessionId" .= ("x" :: Text), "toolCall" .= Aeson.object (("sessionUpdate" .= ("tool_call" :: Text)) : details "pending"), "options" .= ([] :: [Aeson.Value])]])
            awaitPermission permission
            result <- callThrough name input
            notify "tool_call_update" (details "completed")
            pure result
        prompt identifier user = do
            Monad.void (IORef.atomicModifyIORef' prompts (\count -> (count + 1, ())))
            case Text.words user of
                "echo" : _ -> say (Text.drop 5 user) >> finish identifier "end_turn"
                "uncounted" : _ -> say (Text.drop 10 user) >> finishUncounted identifier "end_turn"
                "think" : _ -> chunk "agent_thought_chunk" "hm" >> say (Text.drop 6 user) >> finish identifier "end_turn"
                ["count"] -> do
                    loaded <- IORef.readIORef loadedSteps
                    count <- IORef.readIORef prompts
                    say ("steps=" <> Text.pack (show loaded) <> " prompts=" <> Text.pack (show count)) >> finish identifier "end_turn"
                "refuse" : _ -> say "I can't help with that." >> finish identifier "refusal"
                "fail" : _ -> refuseWith identifier "Not logged in"
                "die" : _ -> do
                    died <- Directory.doesFileExist (logFile <> ".died")
                    if died then say "alive" >> finish identifier "end_turn" else writeFile (logFile <> ".died") "" >> Exit.exitWith (Exit.ExitFailure 3)
                "drift" : _ -> Monad.forever (chunk "agent_message_chunk" "." >> Concurrent.threadDelay 20000)
                "unknown" : _ -> notify "tool_call" ["toolCallId" .= ("call-x" :: Text), "name" .= ("run_command" :: Text), "rawInput" .= Aeson.object [], "status" .= ("in_progress" :: Text)] >> Concurrent.threadDelay 60000000
                "bad" : _ -> do
                    notify "tool_call" ["toolCallId" .= ("call-bad" :: Text), "name" .= ("mcp_relayer_zzz" :: Text), "rawInput" .= Aeson.object [], "status" .= ("failed" :: Text)]
                    say "recovered" >> finish identifier "end_turn"
                "tool" : _ -> do
                    let planned = calls (Text.drop 5 user)
                    recordStep planned
                    recordTokens 1000
                    results <- mapM (uncurry toolCall) planned
                    say ("got: " <> Text.intercalate "," results) >> finish identifier "end_turn"
                _ -> say ("heard: " <> user) >> finish identifier "end_turn"
        handle line = do
            logLine ("IN " <> ByteString.Char8.unpack line)
            case Aeson.decodeStrict line of
                Just (Aeson.Object message)
                    | Just method <- text (Aeson.KeyMap.lookup "method" message)
                    , Just identifier <- Aeson.KeyMap.lookup "id" message -> do
                        let parameters = Maybe.fromMaybe Aeson.Null (Aeson.KeyMap.lookup "params" message)
                        case method of
                            "initialize" -> answer identifier (Aeson.object ["protocolVersion" .= (1 :: Int), "agentCapabilities" .= Aeson.object []])
                            "authenticate" -> answer identifier (Aeson.object [])
                            "session/load" -> do
                                let session = Text.unpack (Maybe.fromMaybe "" (Aeson.Types.parseMaybe (Aeson.withObject "parameters" (Aeson..: "sessionId")) parameters))
                                IORef.writeIORef sessionName session

                                (steps, recordLength) <- readConversation session
                                IORef.writeIORef loadedSteps steps
                                logLine ("LOAD " <> session <> " steps=" <> show steps <> " record=" <> show recordLength)
                                startShim parameters
                                answer identifier (Aeson.object ["sessionId" .= session])
                            "session/set_model" -> do
                                let slug = Maybe.fromMaybe "" (Aeson.Types.parseMaybe (Aeson.withObject "parameters" (Aeson..: "modelId")) parameters)
                                logLine ("MODEL " <> Text.unpack slug)
                                known <- IORef.atomicModifyIORef' refusedModel (True,)
                                if "gemini-late" `Text.isPrefixOf` slug && not known then refuseWith identifier ("Unknown model ID: " <> slug) else answer identifier (Aeson.object [])
                            "session/prompt" -> do
                                let blocks = Maybe.fromMaybe [] (Aeson.Types.parseMaybe (Aeson.withObject "parameters" (Aeson..: "prompt")) parameters) :: [Aeson.Value]
                                    promptText = Text.intercalate "\n" [words' | Aeson.Object block <- blocks, Just "text" <- [Aeson.KeyMap.lookup "type" block], Just words' <- [text (Aeson.KeyMap.lookup "text" block)]]
                                logLine ("IMAGES " <> show (length [() | Aeson.Object block <- blocks, Aeson.KeyMap.lookup "type" block == Just "image"]))
                                prompt identifier promptText
                            _ -> answer identifier (Aeson.object [])
                _ -> pure ()
        loop = do
            eof <- IO.isEOF
            Monad.unless eof (ByteString.Char8.getLine >>= handle >> loop)
    loop `Exception.catch` \(Exception.SomeException _) -> pure ()
  where
    text = \case
        Just (Aeson.String words') -> Just words'
        _ -> Nothing
    chunks words' = if Text.length words' <= 3 then [words'] else Text.take 3 words' : chunks (Text.drop 3 words')
    names value = [name | Aeson.Object tool <- toolsOf value, Just (Aeson.String name) <- [Aeson.KeyMap.lookup "name" tool]]
    toolsOf value = case Aeson.Types.parseMaybe (Aeson.withObject "reply" \object -> object Aeson..: "result" >>= (Aeson..: "tools")) value of
        Just tools -> tools :: [Aeson.Value]
        Nothing -> []
    textsOf value = case Aeson.Types.parseMaybe (Aeson.withObject "reply" \object -> object Aeson..: "result" >>= (Aeson..: "content")) value of
        Just blocks -> [words' | Aeson.Object block <- blocks :: [Aeson.Value], Just (Aeson.String words') <- [Aeson.KeyMap.lookup "text" block]]
        Nothing -> []
    calls listed = [(name, Maybe.fromMaybe (Aeson.object []) (Aeson.decodeStrict (Text.Encoding.encodeUtf8 (Text.strip rawInput)))) | piece <- Text.splitOn "|" listed, let (name, rawInput) = Text.breakOn " " (Text.strip piece), not (Text.null name)]
