-- | What keeps a server connected and stands between it, the agent's ledger and the agent's statements.
module Merkavah.MCP.Server (Transport (..), Login (..), Settings (..), settings, serverWith, moduleOn, waitingOn) where

import Control.Concurrent.Async (concurrently_, race, race_)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, orElse, readTVar, readTVarIO, retry, stateTVar, swapTVar, writeTVar)
import Control.Exception (bracket, handle)
import Control.Monad (forever, void, when)
import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_, toList)
import Data.List (find, mapAccumL)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Data.Time (NominalDiffTime, diffUTCTime, getCurrentTime)
import Facetious (Address (UnixSocket), ConnectionFailure, Listener (..), identity, listenAt, loadKeyPair, receive, send, userDirectory)
import Facetious qualified
import Kushim (Entry (..), Event, Mark (..), Mode (RO), SQLData (SQLText), Transaction, Where (..), ofKind)
import Kushim qualified
import Merkavah.Agent (Agent (..), onBranch)
import Merkavah.Event (asked, known, newEvent, timed)
import Merkavah.Inference qualified as Inference
import Merkavah.MCP.Allowance
import Merkavah.MCP.Call (Asked (..), Server (..))
import Merkavah.MCP.Check (wrongIn)
import Merkavah.MCP.Connection
import Merkavah.MCP.Content (Content (..), contentIn)
import Merkavah.MCP.Content qualified as Content
import Merkavah.MCP.Module (Module (..), functions, moduleName, moduleOf, signature)
import Merkavah.MCP.OAuth qualified as OAuth
import Merkavah.MCP.Schema (Tool (..), mirrored, toolIn)
import Merkavah.Moment (now, sleep)
import Merkavah.Picture (pictureType, stored)
import Merkavah.Run (ledgerPath, unlessForked)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS (getGlobalManager)
import Network.Socket (close)
import Replumb.Client (hashOf, hashToText)
import System.Directory (XdgDirectory (XdgCache, XdgState), createDirectoryIfMissing, doesFileExist, getXdgDirectory, renameFile)
import System.FilePath ((<.>), (</>))
import System.Posix.Files (ownerModes, setFileMode)
import System.Timeout (timeout)

data Transport
    = -- | A program, over its standard input and output. It has the agent's environment, and with it the fakes of the agent's secrets.
      Command FilePath [Text]
    | -- | A URL: @https@ for Streamable HTTP, @wss@ or @mcpl@ for a WebSocket. Without TLS it has to be on this machine.
      Address Text Login

-- | How the server knows whose agent this is.
data Login
    = Anyone
    | -- | A bearer token, read anew for each connection.
      Token (IO Text)
    | -- | When the server wants a login, the people who look after the agent are asked, with the link, and 'Merkavah.MCP.Session.login' takes the address that they paste back. The tokens lie in a file that the agent can read, so this isn't for a machine where agents hold only fakes.
      OAuth

data Settings = Settings
    { cache, kept :: FilePath
    -- ^ The directories for the modules and sockets, and for logins.
    , settling, pause, polling :: NominalDiffTime
    -- ^ How long a server is away before the agent is told, the longest wait before it is tried again, and how often its tools are asked for.
    , rate :: Rate
    -- ^ How many characters a server may bring into the ledger.
    }

settings :: IO Settings
settings = do
    cache <- getXdgDirectory XdgCache ("merkavah" </> "mcp")
    kept <- getXdgDirectory XdgState ("merkavah" </> "mcp")
    pure Settings{cache, kept, settling = 30, pause = 60, polling = 600, rate = Rate{capacity = 60_000, perMinute = 1_000}}

data Status
    = Trying
    | Up Connection Text [Tool]
    | Down Text
    | -- | It waits for a login at this link.
      Wanting Text

-- | The server's part of an agent, whose forks use the original's connection.
serverWith :: Settings -> Text -> Transport -> Mark -> Agent
serverWith given name transport = unlessForked \branch -> Agent \ledger -> do
    place <- (\path -> Text.unpack (Text.take 16 (hashToText (hashOf (path, branch.name, name))))) <$> ledgerPath
    for_ [given.cache, given.kept] \directory -> createDirectoryIfMissing True directory >> setFileMode directory ownerModes
    allowance <- newAllowance given.rate
    status <- newTVarIO Trying
    again <- newTVarIO (0 :: Int)
    refused <- newTVarIO (0 :: Int)
    channels <- newTVarIO Set.empty
    manager <- getGlobalManager
    let own = Server{socket = given.cache </> place <.> "socket", name}
        loginFile = given.kept </> place <.> "json"
        tell event = Kushim.transact ledger (void (Kushim.extend branch event))
    foldr1
        concurrently_
        [ keeping given manager transport loginFile status again (taking ledger branch allowance refused channels)
        , announcing given allowance status own tell (onBranch ledger branch (stateOn name))
        , presenting allowance status own (given.cache </> place) tell (onBranch ledger branch (lastOf "tools" name))
        , counting given allowance refused name tell
        , answering manager loginFile status again own
        ]
  where
    taking ledger branch allowance refused channels method parameters = case method of
        "push/event" -> do
            taken <- push Pushed{key = text "eventId" parameters, channel = Nothing, by = Nothing, number = Nothing, tags = strings "tags" parameters, content = maybe [] contentIn (inner "payload" parameters)}
            pure (Right (object (outcome taken)))
        "channels/incoming" -> do
            registered <- readTVarIO channels
            results <- traverse (incoming registered) (objects "messages" parameters)
            pure (Right (object ["results" .= results]))
        "channels/register" -> registering (objects "channels" parameters)
        "channels/changed" -> do
            atomically (modifyTVar' channels (`Set.difference` Set.fromList (strings "removed" parameters)))
            registering (objects "added" parameters <> objects "updated" parameters)
        _ -> pure (Left (Refusal (if method `elem` denied then -32002 else -32601) (method <> " isn't granted")))
      where
        denied = ["inference/request", "context/beforeInference", "model/info", "sampling/createMessage", "elicitation/create", "roots/list"]
        outcome taken = ("accepted" .= taken) : ["reason" .= ("too much at once: try again later" :: Text) | not taken]
        incoming registered fields
            | channel `Set.member` registered = do
                let number = text "messageId" fields
                taken <- push Pushed{key = channel <> "\n" <> number, channel = Just channel, by = text "name" <$> inner "author" fields, number = Just number, tags = strings "tags" fields, content = contentIn fields}
                pure (object (("messageId" .= number) : outcome taken))
            | otherwise = pure (object ["messageId" .= text "messageId" fields, "accepted" .= False, "reason" .= ("the channel isn't registered" :: Text)])
          where
            channel = text "channelId" fields
        -- a set of ids that could grow for ever would be a way to flood too
        registering descriptors = do
            results <- atomically (stateTVar channels \before -> swap (mapAccumL register before (map (text "id") descriptors)))
            pure (Right (object ["results" .= results]))
        register before channel
            | channel `Set.member` before || Set.size before < 10_000 && Text.length channel <= 500 = (Set.insert channel before, object ["id" .= channel, "accepted" .= True])
            | otherwise = (before, object ["id" .= Text.take 500 channel, "accepted" .= False, "reason" .= ("too many channels" :: Text)])
        swap (before, after) = (after, before)
        push pushed = do
            let (event, parts, cost) = pushedEvent name pushed
            taken <- spend allowance cost
            if taken
                then do
                    at <- now
                    before <- onBranch ledger branch (Kushim.query (Kushim.newest 1 (ofKind "pushed" <> Where "header ->> '$.\".event\"' = ?" [SQLText (keyOf pushed)])))
                    when (null before) do
                        body <- stored ledger parts
                        void (Kushim.transact ledger (Kushim.extend branch (event (timed at) body)))
                    pure True
                else False <$ atomically (modifyTVar' refused (+ 1))
        keyOf pushed = hashToText (hashOf (name, pushed.key))
        pushedEvent from' pushed =
            let (cost, parts) = mapAccumL part 0 pushed.content
                fields = [("from", from'), (".event", keyOf pushed)] <> [("in", short channel) | Just channel <- [pushed.channel]] <> [("by", short by) | Just by <- [pushed.by], by /= ""] <> [("id", short number) | Just number <- [pushed.number]] <> [("tags", Text.unwords (map short (take 10 pushed.tags))) | not (null pushed.tags)]
             in (\times -> newEvent "pushed" (fields <> times), parts, fromIntegral (300 + sum (map (Text.length . snd) fields)) + cost)
        short = Text.take 200
        -- a text goes on until the event has 8,000 characters, and a picture weighs as much as it does for a context, and its bytes
        part cost = \case
            File _ bytes
                | Just mediaType <- pictureType bytes
                , weight <- 3_500 + fromIntegral (ByteString.length bytes) / 20
                , cost + weight <= given.rate.capacity / 2 ->
                    (cost + weight, Inference.File{mediaType, content = bytes})
            content ->
                let said = Content.inWords content
                    kept = max 0 (8_000 - truncate cost)
                    left = Text.length said - kept
                    shown = if left > 0 then Text.take kept said <> " … (" <> Text.show left <> " characters more were left out)" else said
                 in (cost + fromIntegral (Text.length shown), Inference.Text shown)

data Pushed = Pushed {key :: Text, channel, by, number :: Maybe Text, tags :: [Text], content :: [Content]}

text :: Aeson.Key -> Object -> Text
text key fields = case KeyMap.lookup key fields of
    Just (String found) -> found
    _ -> ""

inner :: Aeson.Key -> Object -> Maybe Object
inner key fields = case KeyMap.lookup key fields of
    Just (Object found) -> Just found
    _ -> Nothing

strings :: Aeson.Key -> Object -> [Text]
strings key fields = case KeyMap.lookup key fields of
    Just (Array values) -> [found | String found <- toList values]
    _ -> []

objects :: Aeson.Key -> Object -> [Object]
objects key fields = case KeyMap.lookup key fields of
    Just (Array values) -> [found | Object found <- toList values]
    _ -> []

-- | The last event of the kind about the server, if the branch has one.
lastOf :: Text -> Text -> Transaction RO [Entry]
lastOf kind name = Kushim.query (Kushim.newest 1 (ofKind kind <> Where "header ->> '$.from' = ?" [SQLText name]))

-- | What the agent was last told of whether the server is there.
stateOn :: Text -> Transaction RO [Entry]
stateOn name = Kushim.query (Kushim.newest 1 (ofKind "server" <> Where "header ->> '$.from' = ? AND header ->> '$.\".state\"' IS NOT NULL" [SQLText name]))

-- | Where the agent answers for a server that wanted a login.
waitingOn :: Text -> Transaction RO [Server]
waitingOn name = mapMaybe (fmap (\place -> Server{socket = Text.unpack place, name}) . known ".socket") <$> stateOn name

-- | Where the module of the server is that the branch was last told of.
moduleOn :: Text -> Transaction RO [FilePath]
moduleOn name = mapMaybe (fmap Text.unpack . known ".module") <$> lastOf "tools" name

-- | Connects, asks for the tools now and then and when they change, and begins again once the connection is over: soon at first, and ever later while that comes to nothing.
keeping :: Settings -> HTTP.Manager -> Transport -> FilePath -> TVar Status -> TVar Int -> Handler -> IO ()
keeping given manager transport loginFile status again handler = go 1
  where
    go wait = do
        begun <- getCurrentTime
        seen <- readTVarIO again
        outcome <- connected manager place handler \connection ->
            let using before =
                    toolsOf connection >>= \case
                        Left why -> pure why
                        Right tools -> do
                            atomically (writeTVar status (Up connection connection.instructions tools))
                            next <- timeout (truncate (given.polling * 1_000_000)) (atomically ((Left <$> connection.over) `orElse` (connection.changes >>= \count -> Right count <$ check (count /= before))))
                            case next of
                                Just (Left why) -> pure (Lost why)
                                Just (Right count) -> sleep 1 >> using count
                                Nothing -> using before
             in atomically connection.changes >>= using
        let why = either id id outcome
        link <- case (transport, why) of
            (Address address OAuth, Unauthorised challenge) -> waitingLink address challenge
            _ -> pure (Left (said why))
        atomically (writeTVar status (either Down Wanting link))
        ended <- getCurrentTime
        let next = if ended `diffUTCTime` begun > given.pause then 1 else min given.pause (2 * wait)
        case link of
            Right _ -> atomically (readTVar again >>= check . (/= seen)) >> go 1
            Left _ -> race_ (sleep next) (atomically (readTVar again >>= check . (/= seen))) >> go next
    said = \case
        Lost why -> why
        failure -> inWords failure
    place = case transport of
        Command program arguments -> Program program arguments
        Address address login ->
            Site
                { address
                , token = case login of
                    Anyone -> pure Nothing
                    Token reading -> Just . Text.strip <$> reading
                    OAuth -> readLogin loginFile >>= \found -> (\at -> found >>= OAuth.current at) <$> getCurrentTime
                , renew = \_ -> case login of
                    OAuth -> readLogin loginFile >>= maybe (pure False) (\found -> OAuth.refresh manager found >>= either (const (pure False)) (fmap (const True) . writeLogin loginFile))
                    _ -> pure False
                }
    -- the one that waits already is asked for no second time
    waitingLink address challenge =
        readLogin loginFile >>= \case
            Just OAuth.Login{pending = Just pending} -> pure (Right pending.link)
            _ ->
                OAuth.begin manager address challenge >>= \case
                    Left why -> pure (Left ("it wants a login, but " <> why))
                    Right login -> maybe (Left "it wants a login") (Right . (.link)) login.pending <$ writeLogin loginFile login

readLogin :: FilePath -> IO (Maybe OAuth.Login)
readLogin path = doesFileExist path >>= \there -> if there then Aeson.decodeStrict <$> ByteString.readFile path else pure Nothing

writeLogin :: FilePath -> OAuth.Login -> IO ()
writeLogin path login = Lazy.writeFile (path <.> "new") (Aeson.encode login) >> renameFile (path <.> "new") path

-- | All pages of them, up to two megabytes, for which an empty page counts too.
toolsOf :: Connection -> IO (Either Failure [Tool])
toolsOf connection = go 0 [] Nothing
  where
    go size found cursor
        | size > (2_000_000 :: Int) = pure (Left (Answered "its list of tools has more than 2 MB"))
        | otherwise =
            fromMaybe (Left (Lost "it didn't say within a minute what its tools are")) <$> timeout 60_000_000 (connection.request [] "tools/list" (KeyMap.fromList ["cursor" .= next | Just next <- [cursor :: Maybe Text]])) >>= \case
                Left why -> pure (Left why)
                Right result -> do
                    let tools = case KeyMap.lookup "tools" result of
                            Just (Array values) -> toList values
                            _ -> []
                        size' = size + 1_000 + fromIntegral (Lazy.length (Aeson.encode result))
                    case KeyMap.lookup "nextCursor" result of
                        Just (String next) | size' <= 2_000_000 -> go size' (tools : found) (Just next)
                        _ | size' > 2_000_000 -> go size' found Nothing
                        _ -> pure (Right (mapMaybe toolIn (concat (reverse (tools : found)))))

-- | Tells the agent when the server is away or back, or wants a login, each once.
announcing :: Settings -> Allowance -> TVar Status -> Server -> (Event -> IO ()) -> IO [Entry] -> IO ()
announcing given allowance status Server{socket = place, name} tell before = before >>= go . fromMaybe "up" . (>>= known ".state") . listToMaybe
  where
    go told = do
        next <- atomically (readTVar status >>= \found -> maybe retry (\state -> found <$ check (state /= told)) (stateOf found))
        isSo <- case next of
            Down _ -> sleep given.settling >> (== Just "down") . stateOf <$> readTVarIO status
            _ -> pure True
        if isSo then stated next >> go (fromMaybe told (stateOf next)) else go told
    stateOf = \case
        Trying -> Nothing
        Up{} -> Just "up"
        Down _ -> Just "down"
        Wanting link -> Just (hashToText (hashOf link))
    stated next = do
        let body = case next of
                Down why -> name <> " can't be reached, and is tried again: " <> Text.take 600 why
                Wanting _ -> name <> " wants a login, and your people were sent the link. They answer with an address, which goes here: `login " <> Text.show name <> " \"http://127.0.0.1…\"`"
                _ -> name <> " can be reached again."
        spendLater allowance (fromIntegral (300 + Text.length body))
        at <- now
        for_ [link | Wanting link <- [next]] \link -> tell (asked at (name <> " wants a login. Open this, log in, and answer with the address that the browser ends at, though no page is there:\n" <> link))
        tell (newEvent "server" ([("from", name), (".socket", Text.pack place)] <> [(".state", state) | Just state <- [stateOf next]] <> timed at) body)

-- | Writes the module whenever the tools are others, and tells the agent if its functions are.
presenting :: Allowance -> TVar Status -> Server -> FilePath -> (Event -> IO ()) -> IO [Entry] -> IO ()
presenting allowance status own directory tell before = do
    createDirectoryIfMissing True directory
    before >>= go "" . fromMaybe "" . (>>= known ".functions") . listToMaybe
  where
    path = directory </> Text.unpack (moduleName own.name) <.> "hs"
    listed = directory </> "functions"
    go written told = do
        (instructions, tools) <-
            atomically $
                readTVar status >>= \case
                    Up _ instructions tools -> pure (instructions, tools)
                    _ -> retry
        let made = moduleOf own instructions tools
            lines' = map signature made.functions
            state = hashToText (hashOf lines')
        when (made.source /= written) (Text.IO.writeFile (path <.> "new") made.source >> renameFile (path <.> "new") path)
        when (state /= told) do
            old <- doesFileExist listed >>= \there -> if there && told /= "" then Text.lines <$> Text.IO.readFile listed else pure []
            let body = announcement own.name old lines' (length (functions tools) - length lines')
            spendLater allowance (fromIntegral (300 + Text.length body))
            Text.IO.writeFile listed (Text.unlines lines')
            at <- now
            tell (newEvent "tools" ([("from", own.name), (".functions", state), (".module", Text.pack path)] <> timed at) body)
        -- until it says something else
        atomically $
            readTVar status >>= \case
                Up _ instructions' tools' -> check (instructions' /= instructions || tools' /= tools)
                _ -> retry
        go made.source state

-- | What to run, and which functions came (+) and went (-), as far as six thousand characters go.
announcement :: Text -> [Text] -> [Text] -> Int -> Text
announcement name before after left =
    Text.intercalate "\n" (["Run this to have " <> name <> "'s tools as they are now:", "useServer " <> Text.show name] <> shown <> [Text.show (length changed - length shown) <> " changes more: `docOf " <> Text.show (moduleName name) <> "` lists all functions." | length shown < length changed] <> [Text.show left <> " tools are left out, as there are too many." | left > 0])
  where
    changed = map ("- " <>) (without before after) <> map ("+ " <>) (without after before)
    without these others = let known' = Set.fromList others in filter (`Set.notMember` known') these
    cut = map (\line -> if Text.length line > 400 then Text.take 400 line <> " …" else line) changed
    shown = map fst (takeWhile ((<= 6_000) . snd) (zip cut (drop 1 (scanl (+) (0 :: Int) (map Text.length cut)))))

-- | Says now and then how much of what the server pushed was refused.
counting :: Settings -> Allowance -> TVar Int -> Text -> (Event -> IO ()) -> IO ()
counting given allowance refused name tell = forever do
    atomically (readTVar refused >>= check . (> 0))
    sleep given.pause
    spendLater allowance 400
    count <- atomically (swapTVar refused 0)
    at <- now
    tell (newEvent "server" (("from", name) : timed at) (name <> " pushed too much at once, and " <> Text.show count <> " of its events were refused."))

-- | Answers the agent's statements, and nobody else.
answering :: HTTP.Manager -> FilePath -> TVar Status -> TVar Int -> Server -> IO ()
answering manager loginFile status again own = do
    keys <- userDirectory >>= loadKeyPair . (</> "identity")
    bracket (listenAt (UnixSocket own.socket)) close \socket ->
        Facetious.serve Listener{keys, socket} (\who -> pure (if who == identity keys then Just () else Nothing)) \() connection ->
            receive connection >>= \message -> for_ (message >>= Aeson.decodeStrict) \question ->
                -- a statement that is stopped hangs up
                race (handle (\(_ :: ConnectionFailure) -> pure ()) (void (receive connection))) (answer question) >>= \case
                    Left () -> pure ()
                    Right found -> send connection (Lazy.toStrict (Aeson.encode (found :: Either Text Value)))
  where
    answer = \case
        Login address ->
            readLogin loginFile >>= \case
                Nothing -> pure (Left (own.name <> " waits for no login"))
                Just login ->
                    OAuth.finish manager address login >>= \case
                        Left why -> pure (Left why)
                        Right done -> do
                            writeLogin loginFile done
                            atomically (modifyTVar' again (+ 1))
                            pure (Right Null)
        Call tool arguments -> do
            found <- atomically (readTVar status >>= \case Trying -> retry; other -> pure other)
            case found of
                Up connection _ tools -> case find ((== tool) . (.name)) tools of
                    Nothing -> pure (Left (own.name <> " has no tool " <> tool <> " any more. Run this: useServer " <> Text.show own.name))
                    Just this -> case (arguments, wrongIn this arguments) of
                        (Object fields, []) -> resulting <$> connection.request [("Mcp-Param-" <> name, value) | (name, value) <- mirrored this fields] "tools/call" (KeyMap.fromList ["name" .= tool, "arguments" .= fields])
                        (_, wrong) -> pure (Left (Text.intercalate "\n" ("Nothing was sent to " <> own.name <> ":" : take 10 wrong)))
                Down why -> pure (Left (own.name <> " can't be reached, and is tried again: " <> why))
                Wanting _ -> pure (Left (own.name <> " wants a login, which your people were asked for"))
                Trying -> pure (Left (own.name <> " isn't there yet"))
    resulting = \case
        Left failure -> Left (own.name <> ": " <> inWords failure)
        Right result
            | KeyMap.lookup "isError" result == Just (Bool True) -> Left (own.name <> ": " <> Text.intercalate "\n" (map Content.inWords (contentIn result)))
            | KeyMap.lookup "resultType" result == Just (String "input_required") -> Left (own.name <> " asks a person for something in the middle of the call, which it can't here")
            | otherwise -> Right (Object result)
