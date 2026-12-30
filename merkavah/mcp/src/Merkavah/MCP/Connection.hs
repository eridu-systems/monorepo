-- | A connection to an MCP server, over whichever transport, of the revision without a handshake (2026-07-28) or an earlier one.
module Merkavah.MCP.Connection (Place (..), Connection (..), Failure (..), inWords, Handler, Refusal (..), connected) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (STM, atomically, check, modifyTVar', newEmptyTMVarIO, newTVarIO, orElse, readTMVar, readTVar, readTVarIO, retry, stateTVar, swapTVar, tryPutTMVar, tryReadTMVar, writeTVar)
import Control.Exception (IOException, catch, displayException, finally, handle, onException, throwIO, try)
import Control.Monad (guard, unless, void, when)
import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.CaseInsensitive qualified as CaseInsensitive
import Data.Foldable (for_, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Merkavah.MCP.Wire
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.Internal qualified as HTTP (Connection (..))
import Network.HTTP.Types qualified as HTTP
import Network.WebSockets qualified as WebSockets
import Network.WebSockets.Stream qualified as WebSockets.Stream
import System.IO (Handle, hClose, hFlush)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (CreatePipe), createProcess, getPid, getProcessExitCode, proc, waitForProcess)
import System.Timeout (timeout)

-- | Where a server is, with what gives the token to show there, and what is done when it isn't taken, which is given the server's challenge and says if there is another to try.
data Place
    = Program FilePath [Text]
    | Site {address :: Text, token :: IO (Maybe Text), renew :: Text -> IO Bool}

data Connection = Connection
    { request :: [(Text, Text)] -> Text -> Object -> IO (Either Failure Object)
    -- ^ The headers are for HTTP. An exception cancels the request.
    , over :: STM Text
    -- ^ Why the connection has ended, once it has.
    , changes :: STM Int
    -- ^ How often the server said that its tools changed.
    , instructions :: Text
    }

-- | Why a request has no result. After the last two the server may have done what was asked all the same.
data Failure
    = -- | The server said no.
      Answered Text
    | Unsent Text
    | Unauthorised Text
    | TooLong
    | Lost Text
    deriving (Eq, Show)

inWords :: Failure -> Text
inWords = \case
    Answered why -> why
    Unsent why -> "it can't be reached: " <> why
    Unauthorised _ -> "it wants a login, or doesn't take the one that it got"
    TooLong -> "its answer had more than " <> Text.show (most `div` 1_000_000) <> " MB and was left out. It may have done its work: ask for less."
    Lost why -> "its answer is lost, and it may have done its work: " <> why

-- | Answers what an MCPL server asks or says, by the method and its parameters.
type Handler = Text -> Object -> IO (Either Refusal Value)

data Refusal = Refusal Int Text

-- | Runs the action with a connection, or says why there is none.
connected :: HTTP.Manager -> Place -> Handler -> (Connection -> IO a) -> IO (Either Failure a)
connected manager place handler action = case place of
    Program program arguments -> greeting (withProgram program arguments)
    Site{address, token, renew} -> case addressed address of
        Left why -> pure (Left (Unsent why))
        Right (True, url) -> greeting (overWebSocket manager url token renew)
        Right (False, url) -> overHTTP manager url token renew action
  where
    -- some servers that know only the handshake end at anything else, and are begun once more
    greeting over =
        over (\wire -> talking Discovering wire handler action) >>= \case
            Left (Unsent _) -> over (\wire -> talking Handshaking wire handler action)
            outcome -> pure outcome

-- | Whether it is a WebSocket, and the URL as HTTP has it. Without TLS it is only this machine.
addressed :: Text -> Either Text (Bool, HTTP.Request)
addressed address = case Text.breakOn "://" address of
    ("https", rest) -> (False,) <$> parsed ("https" <> rest)
    ("wss", rest) -> (True,) <$> parsed ("https" <> rest)
    ("mcpl", rest) -> (True,) <$> parsed ("https" <> rest)
    ("http", rest) -> (False,) <$> (parsed ("http" <> rest) >>= here)
    ("ws", rest) -> (True,) <$> (parsed ("http" <> rest) >>= here)
    _ -> Left "its address is no URL of https, wss or mcpl"
  where
    -- a redirect would take the token along
    parsed url = maybe (Left "its address is no URL") (\found -> Right found{HTTP.redirectCount = 0, HTTP.responseTimeout = HTTP.responseTimeoutNone}) (HTTP.parseRequest (Text.unpack url))
    here found
        | HTTP.host found `elem` ["localhost", "127.0.0.1", "[::1]", "::1"] = Right found
        | otherwise = Left "without TLS its address has to be on this machine"

client :: Value
client = object ["name" .= ("merkavah" :: Text), "version" .= ("3" :: Text)]

latest, earlier :: Text
latest = "2026-07-28"
earlier = "2025-11-25"

-- | The parameters as the revision without a handshake has them.
withMeta :: Object -> Object
withMeta = KeyMap.insert "_meta" (object ["io.modelcontextprotocol/protocolVersion" .= latest, "io.modelcontextprotocol/clientCapabilities" .= object [], "io.modelcontextprotocol/clientInfo" .= client])

message :: Maybe Int -> Text -> Object -> ByteString
message number method parameters = Lazy.toStrict (Aeson.encode (object (["jsonrpc" .= ("2.0" :: Text), "method" .= method, "params" .= parameters] <> ["id" .= found | Just found <- [number]])))

at :: [Key.Key] -> Object -> Maybe Value
at way fields = case way of
    [] -> Nothing
    [key] -> KeyMap.lookup key fields
    key : rest | Just (Object inner) <- KeyMap.lookup key fields -> at rest inner
    _ -> Nothing

textAt :: [Key.Key] -> Object -> Text
textAt way fields = case at way fields of
    Just (String text) -> text
    _ -> ""

answerIn :: Object -> Either Failure Object
answerIn answer = case (KeyMap.lookup "result" answer, KeyMap.lookup "error" answer) of
    (Just (Object result), _) -> Right result
    (_, Just (Object failure)) -> Left (Answered (textAt ["message"] failure))
    _ -> Left (Answered "it answered with something that isn't JSON-RPC")

-- Streams, on which both ends can speak

data Wire = Wire {send :: ByteString -> IO (), receive :: IO (Either Text Line)}

-- | What is said first.
data Greeting = Discovering | Handshaking

-- | Talks over the wire: greets, and reads until the action ends. What is said waits in a queue, as a server may not read while it writes; one that never does is hung up on.
talking :: Greeting -> Wire -> Handler -> (Connection -> IO a) -> IO (Either Failure a)
talking greeting wire handler action = do
    outgoing <- newTVarIO ([], 0)
    waiting <- newTVarIO (Map.empty, 0 :: Int)
    ended <- newEmptyTMVarIO
    granted <- newTVarIO False
    changed <- newTVarIO 0
    let say text = atomically do
            (texts, size) <- readTVar outgoing
            if size > most then void (tryPutTMVar ended "it doesn't read what it is told") else writeTVar outgoing (text : texts, size + ByteString.length text)
        writing = do
            texts <- atomically (swapTVar outgoing ([], 0) >>= \(texts, _) -> reverse texts <$ check (not (null texts)))
            try (traverse_ wire.send texts) >>= either (\(why :: IOException) -> atomically (void (tryPutTMVar ended (Text.pack (displayException why))))) (const writing)
        settle number outcome = atomically do
            found <- stateTVar waiting \(all', next) -> (Map.lookup number all', (Map.delete number all', next))
            traverse_ ($ outcome) found
        ask = askThen (const (pure ()))
        -- what is done with the answer before anything after it is read
        askThen done method parameters =
            atomically (tryReadTMVar ended) >>= \case
                Just why -> pure (Left (Unsent why))
                Nothing -> do
                    slot <- newEmptyTMVarIO
                    number <- atomically (stateTVar waiting \(all', next) -> (next, (Map.insert next (\outcome -> tryPutTMVar slot outcome >> done outcome) all', next + 1)))
                    flip onException (settle number (Left (Lost "it was stopped")) >> say (message Nothing "notifications/cancelled" (KeyMap.fromList ["requestId" .= number]))) do
                        say (message (Just number) method parameters)
                        atomically (readTMVar slot `orElse` (Left . Lost <$> readTMVar ended))
        reading =
            wire.receive >>= \case
                Left why -> atomically (void (tryPutTMVar ended why))
                Right line -> heard line >> reading
        heard = \case
            Line text -> case Aeson.decodeStrict text of
                Just (Object fields) -> heardObject fields
                _ -> pure ()
            Overlong beginning end -> for_ (numberAround beginning end) (`settle` Left TooLong)
        heardObject fields = case (KeyMap.lookup "method" fields, KeyMap.lookup "id" fields) of
            (Just (String method), Just number) -> do
                may <- readTVarIO granted
                answer <- answered may method (parametersIn fields)
                say (Lazy.toStrict (Aeson.encode (object ["jsonrpc" .= ("2.0" :: Text), "id" .= number, either refusal ("result" .=) answer])))
            (Just (String "notifications/tools/list_changed"), _) -> atomically (modifyTVar' changed (+ 1))
            (Just (String method), _) -> do
                may <- readTVarIO granted
                when may (void (handler method (parametersIn fields)))
            (_, Just number) | Aeson.Success one <- Aeson.fromJSON number -> settle one (answerIn fields)
            _ -> pure ()
        answered may method parameters
            | method == "ping" = pure (Right (object []))
            | may = handler method parameters
            | otherwise = pure (Left (Refusal (-32002) "nothing is granted yet"))
        refusal (Refusal code why) = "error" .= object ["code" .= code, "message" .= why]
        parametersIn fields = case KeyMap.lookup "params" fields of
            Just (Object parameters) -> parameters
            _ -> mempty
        made asking instructions = Connection{request = \_ method -> asking method, over = readTMVar ended, changes = readTVar changed, instructions}
        initialized = do
            let mcpl = object ["version" .= ("0.5" :: Text), "pushEvents" .= True, "channels" .= object ["register" .= True, "incoming" .= True], "featureSets" .= True]
            patient 300 (ask "initialize" (KeyMap.fromList ["protocolVersion" .= earlier, "clientInfo" .= client, "capabilities" .= object ["experimental" .= object ["mcpl" .= mcpl]]])) >>= \case
                Left why -> pure (Left why)
                Right result -> do
                    say (message Nothing "notifications/initialized" mempty)
                    case at ["capabilities", "experimental", "mcpl"] result of
                        Just (Object offered) -> do
                            let grant = granting offered (KeyMap.member "tools" (objectAt ["capabilities"] result))
                                accepting = \case
                                    Right fields | at ["accepted"] fields == Just (Bool True) -> writeTVar granted True
                                    _ -> pure ()
                            void (patient 60 (askThen accepting "featureSets/update" (KeyMap.fromList ["effectiveCapabilities" .= grant])))
                        _ -> pure ()
                    pure (Right (made ask (textAt ["instructions"] result)))
        shaken = case greeting of
            Handshaking -> initialized
            Discovering -> discovered
        discovered =
            timeout 10_000_000 (ask "server/discover" (withMeta mempty)) >>= \case
                Just (Right result) | Nothing <- at ["capabilities", "experimental", "mcpl"] result, supports result -> pure (Right (made (\method -> ask method . withMeta) (textAt ["instructions"] result)))
                Just (Left (Lost why)) -> pure (Left (Unsent why))
                _ -> initialized
    withAsync (reading `finally` atomically (void (tryPutTMVar ended "it hung up"))) \_ -> withAsync writing \_ -> shaken >>= either (pure . Left) (fmap Right . action)

supports :: Object -> Bool
supports result = case at ["supportedVersions"] result of
    Just (Array versions) -> String latest `elem` versions
    _ -> False

objectAt :: [Key.Key] -> Object -> Object
objectAt way fields = case at way fields of
    Just (Object found) -> found
    _ -> mempty

-- | Of what an MCPL server offers, what it may do: its tools, pushes, and messages of its channels. What isn't named is denied.
granting :: Object -> Bool -> [Text]
granting offered hasTools = ["tools" | hasTools] <> ["pushEvents" | offers ["pushEvents"]] <> ["channels." <> Key.toText key | key <- ["register", "incoming"], KeyMap.lookup "channels" offered == Just (Bool True) || offers ["channels", key]]
  where
    offers way = maybe False (`notElem` [Null, Bool False]) (at way offered)

-- | A request that can't take so many seconds.
patient :: Int -> IO (Either Failure a) -> IO (Either Failure a)
patient seconds asking = fromMaybe (Left (Lost ("it didn't answer within " <> Text.show seconds <> " seconds"))) <$> timeout (seconds * 1_000_000) asking

-- | The id of an answer that was too long, which stands before its result or after it.
numberAround :: ByteString -> ByteString -> Maybe Int
numberAround beginning end = case (number (before <> "}"), number ("{" <> ByteString.drop 1 after)) of
    (Just found, _) -> Just found
    (_, found) -> found
  where
    before = fromMaybe start (ByteString.stripSuffix "," start)
    start = fst (ByteString.breakSubstring "\"result\"" beginning)
    after = snd (ByteString.spanEnd (/= closing) (ByteString.dropEnd 1 (ByteString.dropWhileEnd (/= closing) end)))
    closing = 125
    number text = do
        fields <- Aeson.decodeStrict text
        KeyMap.lookup "id" (fields :: Object) >>= \found -> case Aeson.fromJSON found of
            Aeson.Success one -> Just one
            Aeson.Error _ -> Nothing

-- | Runs the program in a process group of its own, whose end is that of the action.
withProgram :: FilePath -> [Text] -> (Wire -> IO (Either Failure a)) -> IO (Either Failure a)
withProgram program arguments action =
    try (createProcess (proc program (map Text.unpack arguments)){std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = True, close_fds = True}) >>= \case
        Left (why :: IOException) -> pure (Left (Unsent (Text.pack (displayException why))))
        Right (Just input, Just output, Just errors, process) -> flip finally (ending process [input, output, errors]) do
            said <- newIORef ""
            let listening = ByteString.hGetSome errors 65536 >>= \chunk -> unless (ByteString.null chunk) (readIORef said >>= writeIORef said . ByteString.copy . ByteString.takeEnd 300 . (<> chunk) >> listening)
                hungUp = do
                    code <- timeout 1_000_000 (waitForProcess process)
                    last' <- Text.strip . decodeUtf8Lenient <$> readIORef said
                    pure (Text.unwords (["it ended" <> maybe "" (\found -> " (" <> Text.show found <> ")") code] <> ["and said last: " <> Text.show last' | not (Text.null last')]))
                -- one that has ended takes nothing, and `receive` says more of that
                send text = (ByteString.hPut input (text <> "\n") >> hFlush input) `catch` \why -> threadDelay 2_000_000 >> throwIO (why :: IOException)
            next <- linesOf most (handle (\(_ :: IOException) -> pure "") (ByteString.hGetSome output 65536))
            withAsync listening \_ -> action Wire{send, receive = next >>= maybe (Left <$> hungUp) (pure . Right)}
        Right _ -> pure (Left (Unsent "it has no pipes"))

-- | It is to end once its input does, and is told so otherwise.
ending :: ProcessHandle -> [Handle] -> IO ()
ending process handles = do
    group <- getPid process
    let ignoring = handle (\(_ :: IOException) -> pure ())
        signal which = for_ group (ignoring . signalProcessGroup which)
        within seconds = timeout (seconds * 1_000_000) (waitForProcess process)
    for_ (take 1 handles) (ignoring . hClose)
    gone <- within 2
    -- what it started may outlive it
    signal sigTERM
    when (gone == Nothing) (void (within 2))
    signal sigKILL
    void (getProcessExitCode process)
    for_ (drop 1 handles) (ignoring . hClose)

-- | Over http-client's connection, which goes by the proxy that the environment names.
overWebSocket :: HTTP.Manager -> HTTP.Request -> IO (Maybe Text) -> (Text -> IO Bool) -> (Wire -> IO (Either Failure a)) -> IO (Either Failure a)
overWebSocket manager url token renew action = go True
  where
    go mayRenew = do
        shown <- token
        outcome <- try (try (HTTP.withConnection url manager (dialled shown)))
        case outcome of
            Left (why :: HTTP.HttpException) -> pure (Left (Unsent (unreached why)))
            Right (Left (why :: IOException)) -> pure (Left (Unsent (Text.pack (displayException why))))
            Right (Right (Left why))
                | Just response <- refusal why
                , WebSockets.responseCode response == 401 -> do
                    let challenge = maybe "" decodeUtf8Lenient (lookup "www-authenticate" (WebSockets.responseHeaders response))
                    again <- if mayRenew then renew challenge else pure False
                    if again then go False else pure (Left (Unauthorised challenge))
            Right (Right (Left why)) -> pure (Left (Unsent (Text.take 300 (Text.pack (displayException why)))))
            Right (Right (Right result)) -> pure result
    refusal = \case
        WebSockets.RequestRejected _ response -> Just response
        WebSockets.MalformedResponse response _ -> Just response
        _ -> Nothing
    dialled shown inner = do
        stream <- WebSockets.Stream.makeStream ((\chunk -> chunk <$ guard (not (ByteString.null chunk))) <$> HTTP.connectionRead inner) (maybe (pure ()) (HTTP.connectionWrite inner . Lazy.toStrict))
        let options = WebSockets.defaultConnectionOptions{WebSockets.connectionFramePayloadSizeLimit = WebSockets.SizeLimit (fromIntegral most), WebSockets.connectionMessageDataSizeLimit = WebSockets.SizeLimit (fromIntegral most)}
            headers = [("Authorization", "Bearer " <> encodeUtf8 found) | Just found <- [shown]]
            path = decodeUtf8Lenient (HTTP.path url <> HTTP.queryString url)
            host = decodeUtf8Lenient (HTTP.host url) <> if HTTP.port url == (if HTTP.secure url then 443 else 80) then "" else ":" <> Text.show (HTTP.port url)
        try (WebSockets.newClientConnection stream (Text.unpack host) (Text.unpack path) options headers) >>= traverse \connection ->
            WebSockets.withPingThread connection 30 (pure ()) (action Wire{send = sent connection, receive = received connection})
    sent connection text = try (WebSockets.sendTextData connection text) >>= either (\(why :: WebSockets.ConnectionException) -> ioError (userError (displayException why))) pure
    received connection =
        try (try (WebSockets.receiveData connection)) >>= \case
            Right (Right text) -> pure (Right (Line text))
            Right (Left (why :: WebSockets.ConnectionException)) -> pure (Left (Text.take 300 (Text.pack (displayException why))))
            Left (why :: IOException) -> pure (Left (Text.pack (displayException why)))

-- Without the request, whose headers have the token.
unreached :: HTTP.HttpException -> Text
unreached = \case
    HTTP.HttpExceptionRequest _ content -> Text.take 300 (Text.pack (show content))
    HTTP.InvalidUrlException _ why -> Text.pack why

-- HTTP, on which only the client asks

data Era = Modern | Handshaken {version :: Text, session :: Maybe ByteString}

overHTTP :: HTTP.Manager -> HTTP.Request -> IO (Maybe Text) -> (Text -> IO Bool) -> (Connection -> IO a) -> IO (Either Failure a)
overHTTP manager url token renew action = do
    era <- newIORef Modern
    let post mayRenew number headers method parameters = do
            shown <- token
            now <- readIORef era
            let body = message number method (case now of Modern -> withMeta parameters; Handshaken{} -> parameters)
                ofEra = case now of
                    Modern -> [("MCP-Protocol-Version", latest), ("Mcp-Method", method)] <> [("Mcp-Name", name) | name <- [textAt ["name"] parameters], name /= ""] <> headers
                    Handshaken{version, session} -> [("MCP-Protocol-Version", version) | version /= ""] <> [("Mcp-Session-Id", decodeUtf8Lenient found) | Just found <- [session]]
                asked = url{HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyBS body, HTTP.requestHeaders = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream"), ("User-Agent", "merkavah/3")] <> [("Authorization", "Bearer " <> encodeUtf8 found) | Just found <- [shown]] <> [(CaseInsensitive.mk (encodeUtf8 name), headerValue value) | (name, value) <- ofEra]}
            outcome <- try (try (HTTP.withResponse asked manager (reading number)))
            case outcome of
                Right (Right (Left (Unauthorised challenge))) | mayRenew -> do
                    again <- renew challenge
                    if again then post False number headers method parameters else pure (Left (Unauthorised challenge))
                Right (Right found) -> pure found
                Right (Left (why :: HTTP.HttpException)) -> pure (Left ((if isUnsent why then Unsent else Lost) (unreached why)))
                Left (why :: IOException) -> pure (Left (Lost (Text.pack (displayException why))))
    next <- newTVarIO (1 :: Int)
    let asking headers method parameters = do
            number <- atomically (stateTVar next \one -> (one, one + 1))
            fmap (fmap snd) (post True (Just number) headers method parameters)
        shake = do
            writeIORef era Handshaken{version = "", session = Nothing}
            number <- atomically (stateTVar next \one -> (one, one + 1))
            patient 60 (post True (Just number) [] "initialize" (KeyMap.fromList ["protocolVersion" .= earlier, "clientInfo" .= client, "capabilities" .= object []])) >>= traverse \(headers, result) -> do
                writeIORef era Handshaken{version = textAt ["protocolVersion"] result, session = lookup "mcp-session-id" headers}
                result <$ patient 60 (post False Nothing [] "notifications/initialized" mempty)
        -- a server that has forgotten the session hasn't done anything
        lasting headers method parameters =
            asking headers method parameters >>= \case
                Left (Answered why) | "HTTP 404" `Text.isPrefixOf` why -> do
                    now <- readIORef era
                    case now of
                        Handshaken{session = Just _} -> shake >>= either (pure . Left) (const (asking headers method parameters))
                        _ -> pure (Left (Answered why))
                found -> pure found
        made instructions = Connection{request = lasting, over = retry, changes = pure 0, instructions}
    patient 60 (asking [] "server/discover" mempty) >>= \case
        Right result | supports result -> Right <$> action (made (textAt ["instructions"] result))
        Left failure | refusesAll failure -> pure (Left failure)
        _ -> shake >>= either (pure . Left) (fmap Right . action . made . textAt ["instructions"])
  where
    refusesAll = \case
        Answered _ -> False
        _ -> True
    isUnsent = \case
        HTTP.HttpExceptionRequest _ content -> case content of
            HTTP.ConnectionFailure _ -> True
            HTTP.ConnectionTimeout -> True
            HTTP.ProxyConnectException{} -> True
            _ -> False
        HTTP.InvalidUrlException _ _ -> True
    reading number response
        | code == 401 = pure (Left (Unauthorised (maybe "" decodeUtf8Lenient (lookup "www-authenticate" headers))))
        | code < 200 || code >= 300 = do
            body <- wholeOf 100_000 chunk
            pure case body >>= Aeson.decodeStrict of
                Just answer | code /= 404 || not (KeyMap.member "error" answer), Left failure@(Answered why) <- answerIn answer, KeyMap.member "error" answer, why /= "" -> Left failure
                _ -> Left (Answered (Text.unwords (["HTTP", Text.show code] <> [Text.take 300 (decodeUtf8Lenient found) | Just found <- [body]])))
        | Nothing <- number = pure (Right (headers, mempty))
        | "text/event-stream" `ByteString.isPrefixOf` fromMaybe "" (lookup "content-type" headers) = linesOf most chunk >>= events []
        | otherwise = maybe (Left TooLong) (maybe (Left (Answered "it answered with something that isn't JSON")) (fmap (headers,) . answerIn) . Aeson.decodeStrict) <$> wholeOf most chunk
      where
        code = HTTP.statusCode (HTTP.responseStatus response)
        headers = HTTP.responseHeaders response
        chunk = HTTP.responseBody response
        -- the data of an event is on one or more lines, and an empty one ends it
        events held next =
            next >>= \case
                Nothing -> maybe (pure (Left (Lost "it hung up"))) pure (ours held)
                Just (Overlong _ _) -> pure (Left TooLong)
                Just (Line "") | Just found <- ours held -> pure found
                Just (Line "") -> events [] next
                Just (Line line)
                    | Just text <- ByteString.stripPrefix "data:" line ->
                        if sum (map ByteString.length held) + ByteString.length text > most then pure (Left TooLong) else events (text : held) next
                    | otherwise -> events held next
        ours held = do
            fields <- Aeson.decodeStrict (ByteString.intercalate "\n" (reverse held))
            guard (KeyMap.lookup "id" fields == fmap (Number . fromIntegral) number && not (KeyMap.member "method" fields))
            Just ((headers,) <$> answerIn fields)

-- | A value that can't stand in a header as it is, in Base64.
headerValue :: Text -> ByteString
headerValue text
    | Text.all (\character -> character >= ' ' && character <= '~') text, Text.strip text == text, not ("=?base64?" `Text.isPrefixOf` text) = encodeUtf8 text
    | otherwise = "=?base64?" <> Encoding.convertToBase Encoding.Base64 (encodeUtf8 text) <> "?="
