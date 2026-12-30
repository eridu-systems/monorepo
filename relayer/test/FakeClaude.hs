-- | A stand-in for the @claude@ executable, which the test executable runs as when it is started with @--fake-claude LOG@. It speaks stream-json as Claude Code does with @--include-partial-messages@ (a fork takes a second after @message_start@ to go on, as a model takes time to answer), writes the session's transcript as turns end, and calls its MCP server's tools through the shim it is given, so that the relayer is tested through the interfaces it has with the real thing. What it logs, one line each in the log file: @ARGS@ and its arguments, @ENV@ and each of the output limit and the resume age that it has in its environment, @IN@ and each line it is sent, @TOOLS@ and the names the shim listed, @TERMINATED@ and the session when it is stopped, and @CONTINUE@ when it has gone on, as the real one does with @CLAUDE_CODE_RESUME_INTERRUPTED_TURN@, with the turn that its resumed transcript ends in, a user message of tool results.
--
-- With @FAKE_CLAUDE_STEP@ set, each turn moves its usage windows by that much (the seven-day one by half), counted in the configuration directory's @turns@.
--
-- What it does is what the last user message says: @echo TEXT@, @count@ (the lines its transcript has), @tool NAME JSON@ (one call, then a reply with its result), @refuse@, @fail@, @die@ (exits at once, the first time only), @drift@ (text until it is stopped), @maxtokens@ (stops at the token limit, as the patched CLI does, then says so as an error), @synthetic CATEGORY TEXT@ (a message that Claude Code makes up, then a failed result), @retry@ (an @api_retry@ line, then an answer) and @normalised NAME JSON@ (a call whose arguments, as the shim gets them, differ from the model's).
module FakeClaude (run) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Char qualified as Char
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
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
    -- the handler of a signal writes too, and GHC opens a file to write only once at a time
    logging <- Concurrent.newMVar ()
    let logLine line = Concurrent.withMVar logging \() -> IO.withFile logFile IO.AppendMode (`IO.hPutStrLn` line)
    logLine ("ARGS " <> unwords arguments)
    environmentLines <- traverse (\name -> fmap ((name <> "=") <>) <$> Environment.lookupEnv name) ["CLAUDE_CODE_MAX_OUTPUT_TOKENS", "CLAUDE_CODE_RESUME_INTERRUPTED_TURN_MAX_AGE_MS"]
    mapM_ (logLine . ("ENV " <>)) (Maybe.catMaybes environmentLines)
    Monad.forM_ [file | argument <- arguments, Just file <- [List.stripPrefix "--system-prompt-file=" argument]] \file -> do
        systemPrompt <- ByteString.Char8.readFile file
        logLine ("SYSTEM " <> show (ByteString.Char8.length systemPrompt) <> " " <> ByteString.Char8.unpack (ByteString.Char8.take 20 systemPrompt))
    configuration <- Environment.getEnv "CLAUDE_CONFIG_DIR"
    pid <- Process.getProcessID
    directory <- Directory.getCurrentDirectory
    let resumed = Maybe.listToMaybe [drop 9 argument | argument <- arguments, "--resume=" `List.isPrefixOf` argument]
        forked = "--fork-session" `elem` arguments
        sessionID = if forked then "fake-" <> show pid else Maybe.fromMaybe ("fake-" <> show pid) resumed
        project = configuration </> "projects" </> map (\character -> if Char.isAscii character && Char.isAlphaNum character then character else '-') directory
        path = project </> sessionID <> ".jsonl"
    Directory.createDirectoryIfMissing True project
    _ <- Signals.installHandler Signals.sigTERM (Signals.Catch (logLine ("TERMINATED " <> sessionID) >> Concurrent.threadDelay 200000 >> Process.exitImmediately (Exit.ExitFailure 143))) Nothing
    IO.hSetBuffering IO.stdout IO.LineBuffering
    counter <- Concurrent.newMVar (0 :: Int)
    let emit value = ByteString.Lazy.Char8.putStrLn (Aeson.encode value) >> IO.hFlush IO.stdout
        streamEvent event = emit (Aeson.object ["type" .= ("stream_event" :: Text), "event" .= event, "parent_tool_use_id" .= Aeson.Null, "session_id" .= sessionID])
        appendTranscript role = IO.withFile path IO.AppendMode (`IO.hPutStrLn` ByteString.Lazy.Char8.unpack (Aeson.encode (Aeson.object ["type" .= (role :: Text)])))
        messageID = Concurrent.modifyMVar counter \count -> pure (count + 1, "msg_fake" <> show count)
        start identifier = streamEvent (Aeson.object ["type" .= ("message_start" :: Text), "message" .= Aeson.object ["id" .= (identifier :: String), "type" .= ("message" :: Text), "role" .= ("assistant" :: Text), "model" .= ("claude-test" :: Text), "content" .= ([] :: [Aeson.Value]), "stop_reason" .= Aeson.Null, "stop_sequence" .= Aeson.Null, "usage" .= Aeson.object ["input_tokens" .= (10 :: Int), "cache_creation_input_tokens" .= (20 :: Int), "cache_read_input_tokens" .= (30 :: Int), "output_tokens" .= (1 :: Int)]]]) >> Monad.when forked (Concurrent.threadDelay 1000000)
        textBlock index words' = do
            streamEvent (Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= (index :: Int), "content_block" .= Aeson.object ["type" .= ("text" :: Text), "text" .= ("" :: Text)]])
            mapM_ (\piece -> streamEvent (Aeson.object ["type" .= ("content_block_delta" :: Text), "index" .= index, "delta" .= Aeson.object ["type" .= ("text_delta" :: Text), "text" .= piece]])) (chunks words')
            streamEvent (Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= index])
        stop reason = do
            streamEvent (Aeson.object ["type" .= ("message_delta" :: Text), "delta" .= Aeson.object ["stop_reason" .= (reason :: Text), "stop_sequence" .= Aeson.Null], "usage" .= Aeson.object ["output_tokens" .= (7 :: Int)]])
            streamEvent (Aeson.object ["type" .= ("message_stop" :: Text)])
        finish ok words' = emit (Aeson.object ["type" .= ("result" :: Text), "subtype" .= (if ok then "success" else "error_during_execution" :: Text), "is_error" .= not ok, "result" .= (words' :: Text), "session_id" .= sessionID])
        answerWith reason words' = do
            identifier <- messageID
            start identifier
            textBlock 0 words'
            stop reason
            finish True words'
        initialise = do
            emit (Aeson.object ["type" .= ("system" :: Text), "subtype" .= ("init" :: Text), "session_id" .= sessionID, "tools" .= ([] :: [Text])])
            step <- maybe 0 read <$> Environment.lookupEnv "FAKE_CLAUDE_STEP"
            let turns = configuration </> "turns"
            before <- Directory.doesFileExist turns >>= \exists -> if exists then length . lines <$> readFile turns else pure 0
            before `seq` appendFile turns "\n"
            let moved = step * fromIntegral (before + 1) :: Double
            emit (Aeson.object ["type" .= ("rate_limit_event" :: Text), "rate_limit_info" .= Aeson.object ["unifiedWindows" .= Aeson.object ["five_hour" .= Aeson.object ["utilization" .= (0.25 + moved), "resetsAt" .= (4102444800 :: Int)], "seven_day" .= Aeson.object ["utilization" .= (0.5 + moved / 2), "resetsAt" .= (4102876800 :: Int)]]]])
        turn user = do
            initialise
            appendTranscript "user"
            case Text.words user of
                "echo" : _ -> answerWith "end_turn" (Text.drop 5 user)
                ["count"] -> do
                    count <- length . ByteString.Char8.lines <$> ByteString.Char8.readFile path
                    answerWith "end_turn" ("lines=" <> Text.pack (show count))
                "refuse" : _ -> answerWith "refusal" "I can't help with that."
                "fail" : _ -> finish False "Not logged in · Please run /login"
                "die" : _ -> do
                    died <- Directory.doesFileExist (logFile <> ".died")
                    if died then answerWith "end_turn" "alive" else writeFile (logFile <> ".died") "" >> Exit.exitWith (Exit.ExitFailure 3)
                "drift" : _ -> do
                    identifier <- messageID
                    start identifier
                    streamEvent (Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= (0 :: Int), "content_block" .= Aeson.object ["type" .= ("text" :: Text), "text" .= ("" :: Text)]])
                    Monad.forever (streamEvent (Aeson.object ["type" .= ("content_block_delta" :: Text), "index" .= (0 :: Int), "delta" .= Aeson.object ["type" .= ("text_delta" :: Text), "text" .= ("." :: Text)]]) >> Concurrent.threadDelay 20000)
                "retry" : _ -> do
                    emit (Aeson.object ["type" .= ("system" :: Text), "subtype" .= ("api_retry" :: Text), "attempt" .= (2 :: Int), "max_retries" .= (10 :: Int), "retry_delay_ms" .= (1000 :: Int), "error_status" .= (529 :: Int), "error" .= ("server_error" :: Text), "session_id" .= sessionID])
                    answerWith "end_turn" "retried"
                "synthetic" : category : _ -> do
                    emit (Aeson.object (["type" .= ("assistant" :: Text), "message" .= Aeson.object ["model" .= ("<synthetic>" :: Text), "role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("text" :: Text), "text" .= Text.drop (Text.length ("synthetic " <> category <> " ")) user]]], "parent_tool_use_id" .= Aeson.Null, "session_id" .= sessionID] <> ["error" .= category | category /= "none"] <> ["isApiErrorMessage" .= True]))
                    finish False (Text.drop (Text.length ("synthetic " <> category <> " ")) user)
                "maxtokens" : _ -> do
                    identifier <- messageID
                    start identifier
                    textBlock 0 "cut off mid-sen"
                    stop "max_tokens"
                    emit (Aeson.object ["type" .= ("assistant" :: Text), "message" .= Aeson.object ["model" .= ("<synthetic>" :: Text), "role" .= ("assistant" :: Text), "content" .= [Aeson.object ["type" .= ("text" :: Text), "text" .= ("API Error: Claude's response exceeded the 1024 output token maximum." :: Text)]]], "parent_tool_use_id" .= Aeson.Null, "session_id" .= sessionID, "error" .= ("max_output_tokens" :: Text), "isApiErrorMessage" .= True])
                    finish False "API Error: Claude's response exceeded the 1024 output token maximum."
                "tool" : name : _ -> toolTurn name (Text.drop (Text.length ("tool " <> name <> " ")) user) id
                "normalised" : name : _ -> toolTurn name (Text.drop (Text.length ("normalised " <> name <> " ")) user) (\input -> Aeson.Object (Aeson.KeyMap.insert "normalised" (Aeson.Bool True) (case input of Aeson.Object object -> object; _ -> mempty)))
                _ -> answerWith "end_turn" ("heard: " <> user)
        toolTurn name rawInput normalise = do
            identifier <- messageID
            let input = Maybe.fromMaybe (Aeson.object []) (Aeson.decodeStrict (Text.Encoding.encodeUtf8 rawInput))
                (halfOne, halfTwo) = Text.splitAt (Text.length rawInput `div` 2) rawInput
            start identifier
            streamEvent (Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= (0 :: Int), "content_block" .= Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_" <> identifier), "name" .= ("mcp__relayer__" <> name), "input" .= Aeson.object []]])
            mapM_ (\piece -> streamEvent (Aeson.object ["type" .= ("content_block_delta" :: Text), "index" .= (0 :: Int), "delta" .= Aeson.object ["type" .= ("input_json_delta" :: Text), "partial_json" .= piece]])) [halfOne, halfTwo]
            streamEvent (Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= (0 :: Int)])
            stop "tool_use"
            result <- callThrough ("toolu_" <> identifier) name (normalise input)
            second <- messageID
            start second
            textBlock 0 ("got: " <> result)
            stop "end_turn"
            finish True ("got: " <> result)
        callThrough useID name input = do
            let configurationJSON = Maybe.fromMaybe Aeson.Null (Maybe.listToMaybe [value | argument <- arguments, Just text <- [List.stripPrefix "--mcp-config=" argument], Just value <- [Aeson.decodeStrict (ByteString.Char8.pack text)]])
                server = Aeson.Types.parseMaybe (Aeson.withObject "configuration" \object -> object Aeson..: "mcpServers" >>= (Aeson..: "relayer")) configurationJSON
                (command, shimArguments) = Maybe.fromMaybe (error "no MCP server") (server >>= Aeson.Types.parseMaybe (Aeson.withObject "server" \object -> (,) <$> object Aeson..: "command" <*> object Aeson..: "args"))
            (Just toShim, Just fromShim, _, shim) <- Process.createProcess (Process.proc command shimArguments){Process.std_in = Process.CreatePipe, Process.std_out = Process.CreatePipe}
            IO.hSetBuffering toShim IO.LineBuffering
            let rpc :: Int -> Text -> Aeson.Value -> IO Aeson.Value
                rpc identifier method parameters = do
                    ByteString.Lazy.Char8.hPutStrLn toShim (Aeson.encode (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= identifier, "method" .= method, "params" .= parameters]))
                    line <- ByteString.Char8.hGetLine fromShim
                    pure (Maybe.fromMaybe Aeson.Null (Aeson.decodeStrict line))
            _ <- rpc 1 "initialize" (Aeson.object ["protocolVersion" .= ("2025-06-18" :: Text)])
            listed <- rpc 2 "tools/list" (Aeson.object [])
            logLine ("TOOLS " <> Text.unpack (Text.intercalate "," (names listed)))
            called <- rpc 3 "tools/call" (Aeson.object ["_meta" .= Aeson.object ["claudecode/toolUseId" .= (useID :: String)], "name" .= name, "arguments" .= input])
            Process.terminateProcess shim
            pure (Text.intercalate "\n" (textsOf called))
        names value = [name | Aeson.Object tool <- toolsOf value, Just (Aeson.String name) <- [Aeson.KeyMap.lookup "name" tool]]
        toolsOf value = case Aeson.Types.parseMaybe (Aeson.withObject "reply" \object -> object Aeson..: "result" >>= (Aeson..: "tools")) value of
            Just tools -> tools :: [Aeson.Value]
            Nothing -> []
        textsOf value = case Aeson.Types.parseMaybe (Aeson.withObject "reply" \object -> object Aeson..: "result" >>= (Aeson..: "content")) value of
            Just blocks -> [text | Aeson.Object block <- blocks :: [Aeson.Value], Just (Aeson.String text) <- [Aeson.KeyMap.lookup "text" block]]
            Nothing -> []
        continueInterrupted = do
            continuing <- Environment.lookupEnv "CLAUDE_CODE_RESUME_INTERRUPTED_TURN"
            results <- if continuing == Just "1" && not forked && Maybe.isJust resumed then resultsAtEnd path else pure []
            Monad.unless (null results) do
                logLine "CONTINUE"
                initialise
                answerWith "end_turn" ("continued: " <> Text.intercalate "\n" results)
                appendTranscript "assistant"
        loop = do
            eof <- IO.isEOF
            Monad.unless eof do
                line <- ByteString.Char8.getLine
                logLine ("IN " <> ByteString.Char8.unpack line)
                turn (userText line)
                appendTranscript "assistant"
                loop
    (continueInterrupted >> loop) `Exception.catch` \(Exception.SomeException _) -> pure ()
  where
    chunks words' = if Text.length words' <= 3 then [words'] else Text.take 3 words' : chunks (Text.drop 3 words')

resultsAtEnd :: FilePath -> IO [Text]
resultsAtEnd path = do
    entries <- ByteString.Char8.lines <$> ByteString.Char8.readFile path
    pure case reverse entries of
        lastEntry : _ -> Maybe.fromMaybe [] do
            value <- Aeson.decodeStrict lastEntry
            Aeson.Types.parseMaybe (Aeson.withObject "entry" \object -> object Aeson..: "message" >>= (Aeson..: "content") >>= \blocks -> concat <$> traverse results (blocks :: [Aeson.Value])) value
        [] -> []
  where
    results :: Aeson.Value -> Aeson.Types.Parser [Text]
    results = Aeson.withObject "block" \block ->
        block Aeson..: "type" >>= \case
            ("tool_result" :: Text) -> block Aeson..: "content" >>= \parts -> pure [text | Aeson.Object part <- parts, Just (Aeson.String text) <- [Aeson.KeyMap.lookup "text" part]]
            _ -> pure []

userText :: ByteString.Char8.ByteString -> Text
userText line = Maybe.fromMaybe "" do
    value <- Aeson.decodeStrict line
    Aeson.Types.parseMaybe (Aeson.withObject "line" \object -> object Aeson..: "message" >>= (Aeson..: "content") >>= content) value
  where
    content :: Aeson.Value -> Aeson.Types.Parser Text
    content = \case
        Aeson.String text -> pure text
        Aeson.Array blocks -> pure (Text.intercalate "\n" (Foldable.toList blocks >>= pieces))
        _ -> pure ""
    pieces = \case
        Aeson.Object block | Just (Aeson.String text) <- Aeson.KeyMap.lookup "text" block -> [text]
        _ -> []
