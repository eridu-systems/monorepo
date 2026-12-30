-- | A relayer on a port of its own, with the stand-ins @claude@ ("FakeClaude") and @agy@ ("FakeAgy") as its CLIs, and the requests the tests make of it.
module Fixture (
    Fixture (..),
    withFixture,
    withAccounts,
    subscriptions,
    withManager,
    post,
    postWithHeaders,
    ask,
    askStreaming,
    conversation,
    geminiConversation,
    withModel,
    withTools,
    withWait,
    withEffort,
    toolUse,
    toolUses,
    toolResults,
    toolResult,
    toolResultContent,
    saidBack,
    (!),
    user,
    assistant,
    replyText,
    logLines,
    launches,
    waitUntil,
) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Network.Wai.Handler.Warp qualified as Warp
import Relayer.Account qualified as Account
import Relayer.Configuration (Backend (..), Configuration (..))
import Relayer.Server qualified as Server
import Relayer.ToolBridge qualified as ToolBridge
import ScriptSupport (writeScript)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Timeout qualified as Timeout

-- | A running relayer: its port and settings, the state directory it keeps its sessions in, the log that the stand-in writes, what the server reported, newest first, and how to end every session it holds.
data Fixture = Fixture {port :: Int, configuration :: Configuration, logFile :: FilePath, reports :: IORef.IORef [String], evict :: IO ()}

-- | Runs the action with a relayer, after the settings have been changed.
withFixture :: (Configuration -> Configuration) -> (Fixture -> IO a) -> IO a
withFixture change = withAccounts change (\_ configuration -> pure (subscriptions configuration))

-- | An account of Claude Code for the Claude models and one of Antigravity for the Gemini models, both in the server's state directory itself.
subscriptions :: Configuration -> [Account.Description]
subscriptions configuration =
    [ Account.Description{name = "claude", models = Account.Prefixed "claude-", source = Account.ClaudeCodeSource{stateDirectory = Just configuration.stateDirectory, command = Nothing, oauthTokenFile = Nothing}}
    , Account.Description{name = "agy", models = Account.Prefixed "gemini-", source = Account.AntigravitySource{stateDirectory = Just configuration.stateDirectory, command = Nothing}}
    ]

-- | As 'withFixture', with the accounts that the directory the fixture works in and its settings give.
withAccounts :: (Configuration -> Configuration) -> (FilePath -> Configuration -> IO [Account.Description]) -> (Fixture -> IO a) -> IO a
withAccounts change accounts action = Temp.withSystemTempDirectory "relayer-test" \directory -> do
    let logFile = directory </> "log"
        stateDirectory = directory </> "state"
    executable <- Environment.getExecutablePath
    claude <- writeScript (directory </> "claude") ("exec " <> show executable <> " --fake-claude " <> show logFile <> " \"$@\"\n")
    agy <- writeScript (directory </> "agy") ("exec " <> show executable <> " --fake-agy " <> show logFile <> " \"$@\"\n")
    shim <- Directory.findExecutable "relayer" >>= maybe (ioError (userError "no relayer on the PATH")) pure
    writeFile logFile ""
    rateLimits <- IORef.newIORef mempty
    reports <- IORef.newIORef []
    Directory.createDirectoryIfMissing True stateDirectory
    let configuration =
            change
                Configuration
                    { stateDirectory
                    , bridge = ToolBridge.socketPath stateDirectory
                    , backend = ClaudeCode
                    , claude
                    , agy
                    , shimCommand = [shim, "mcp-shim"]
                    , apiKey = "test-key"
                    , oauthTokenFile = Nothing
                    , idleGrace = 3600
                    , cacheLifetime = 7200
                    , refreshes = 0
                    , toolTimeout = 3600
                    , rateLimits
                    , report = \what -> IORef.atomicModifyIORef' reports \earlier -> (("REPORT " <> Text.unpack what) : earlier, ())
                    }
    descriptions <- accounts directory configuration
    Server.withApplication configuration descriptions \application evict ->
        Warp.testWithApplication (pure application) \port -> action Fixture{port, configuration, logFile, reports, evict}

-- | A client that waits as long as the response takes.
withManager :: (HTTP.Manager -> IO a) -> IO a
withManager action = HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutNone} >>= action

-- | Posts the JSON to the endpoint with the key, and gives the status and the body.
post :: Fixture -> [HTTP.Header] -> Aeson.Value -> IO (Int, ByteString.Lazy.ByteString)
post fixture headers body = (\(status, _, response) -> (status, response)) <$> postWithHeaders fixture headers body

-- | As 'post', with the response's headers.
postWithHeaders :: Fixture -> [HTTP.Header] -> Aeson.Value -> IO (Int, [HTTP.Header], ByteString.Lazy.ByteString)
postWithHeaders fixture headers body = withManager \manager -> do
    request <- HTTP.parseRequest ("http://127.0.0.1:" <> show fixture.port <> "/v1/messages")
    response <- HTTP.httpLbs request{HTTP.method = "POST", HTTP.requestHeaders = headers, HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode body), HTTP.checkResponse = \_ _ -> pure ()} manager
    pure (HTTP.statusCode (HTTP.responseStatus response), HTTP.responseHeaders response, HTTP.responseBody response)

-- | A conversation as a request, with the key.
conversation :: [Aeson.Value] -> Aeson.Value
conversation messages = Aeson.object ["model" .= ("claude-test" :: Text), "max_tokens" .= (1024 :: Int), "system" .= ("be brief" :: Text), "messages" .= messages]

-- | The field of a JSON object, or null.
(!) :: Aeson.Value -> Aeson.Key -> Aeson.Value
value ! key = case value of
    Aeson.Object object -> Maybe.fromMaybe Aeson.Null (Aeson.KeyMap.lookup key object)
    _ -> Aeson.Null

infixl 9 !

-- | The request for another model.
withModel :: Text -> Aeson.Value -> Aeson.Value
withModel model = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "model" (Aeson.String model) object)
    other -> other

-- | The request with a tool to call, @get_weather@.
withTools :: Aeson.Value -> Aeson.Value
withTools = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "tools" (Aeson.toJSON [Aeson.object ["name" .= ("get_weather" :: Text), "description" .= ("the weather" :: Text), "input_schema" .= Aeson.object ["type" .= ("object" :: Text)]]]) object)
    other -> other

-- | The request with the API's wait tool after its others.
withWait :: Aeson.Value -> Aeson.Value
withWait = \case
    Aeson.Object object | Just (Aeson.Array tools) <- Aeson.KeyMap.lookup "tools" object -> Aeson.Object (Aeson.KeyMap.insert "tools" (Aeson.toJSON (foldr (:) [Aeson.object ["type" .= ("wait_20261101" :: Text), "name" .= ("wait" :: Text)]] tools)) object)
    other -> other

-- | The request at that effort.
withEffort :: Text -> Aeson.Value -> Aeson.Value
withEffort effort = \case
    Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "output_config" (Aeson.object ["effort" .= effort]) object)
    other -> other

-- | The first block of a message, which is its tool call.
toolUse :: Aeson.Value -> Aeson.Value
toolUse message = case message ! "content" of
    Aeson.Array blocks -> Maybe.fromMaybe Aeson.Null (Maybe.listToMaybe (foldr (:) [] blocks))
    _ -> Aeson.Null

-- | The tool calls of a message, in order.
toolUses :: Aeson.Value -> [Aeson.Value]
toolUses message = case message ! "content" of
    Aeson.Array blocks -> [block | block <- foldr (:) [] blocks, block ! "type" == "tool_use"]
    _ -> []

-- | The user message that answers tool calls, each with its text.
toolResults :: [(Aeson.Value, Text)] -> Aeson.Value
toolResults answers = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id"), "content" .= output] | (use, output) <- answers]]

-- | The user message that answers a tool call.
toolResult :: Aeson.Value -> Text -> Aeson.Value
toolResult use output = toolResultContent use (Aeson.toJSON output)

-- | The user message with the result of the call, whose content is the JSON given: text, or a list of blocks.
toolResultContent :: Aeson.Value -> Aeson.Value -> Aeson.Value
toolResultContent use content = Aeson.object ["role" .= ("user" :: Text), "content" .= [Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id"), "content" .= content]]]

-- | A message the model gave, as a client sends it back.
saidBack :: Aeson.Value -> Aeson.Value
saidBack message = Aeson.object ["role" .= ("assistant" :: Text), "content" .= (message ! "content")]

-- | A conversation of a Gemini model as a request.
geminiConversation :: [Aeson.Value] -> Aeson.Value
geminiConversation = withModel "gemini-test" . conversation

-- | A user message of text.
user :: Text -> Aeson.Value
user text = Aeson.object ["role" .= ("user" :: Text), "content" .= text]

-- | An assistant message of text.
assistant :: Text -> Aeson.Value
assistant text = Aeson.object ["role" .= ("assistant" :: Text), "content" .= text]

-- | Asks for a message, and gives the status and the message.
ask :: Fixture -> Aeson.Value -> IO (Int, Aeson.Value)
ask fixture body = do
    (status, response) <- post fixture [("x-api-key", "test-key")] body
    pure (status, Maybe.fromMaybe Aeson.Null (Aeson.decode response))

-- | Asks for a message streamed, and gives the status and the events, each with its name.
askStreaming :: Fixture -> Aeson.Value -> IO (Int, [(Text, Aeson.Value)])
askStreaming fixture body = do
    (status, response) <- post fixture [("x-api-key", "test-key")] (withStream body)
    pure (status, events (Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict response)))
  where
    withStream = \case
        Aeson.Object object -> Aeson.Object (Aeson.KeyMap.insert "stream" (Aeson.Bool True) object)
        other -> other
    events body' = [(Text.drop 7 name, Maybe.fromMaybe Aeson.Null (Aeson.decodeStrict (Text.Encoding.encodeUtf8 (Text.drop 6 payload)))) | block <- Text.splitOn "\n\n" body', [name, payload] <- [Text.lines block]]

-- | The text of a message's text blocks.
replyText :: Aeson.Value -> Text
replyText = \case
    Aeson.Object message
        | Just (Aeson.Array blocks) <- Aeson.KeyMap.lookup "content" message ->
            Text.concat [text | Aeson.Object block <- foldr (:) [] blocks, Just (Aeson.String text) <- [Aeson.KeyMap.lookup "text" block]]
    _ -> ""

-- | What the stand-in has logged so far.
logLines :: Fixture -> IO [String]
logLines fixture = (<>) <$> (lines . ByteString.Lazy.Char8.unpack <$> ByteString.Lazy.readFile fixture.logFile) <*> (reverse <$> IORef.readIORef fixture.reports)

-- | The arguments of each process that was started to serve a session, oldest first.
launches :: Fixture -> IO [String]
launches fixture = filter (/= "--version") . Maybe.mapMaybe (List.stripPrefix "ARGS ") <$> logLines fixture

-- | Waits until the condition holds, for as long as a test may take.
waitUntil :: IO Bool -> IO ()
waitUntil condition = Timeout.timeout 60000000 loop >>= maybe (Exception.throwIO (userError "timed out waiting")) pure
  where
    loop = condition >>= \holds -> if holds then pure () else Concurrent.threadDelay 10000 >> loop
