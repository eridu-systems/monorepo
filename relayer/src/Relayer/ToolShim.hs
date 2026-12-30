-- | The MCP shim, @relayer mcp-shim SOCKET KEY@: the process through which Claude Code calls the tools of a request. It serves MCP over its standard input and output, a JSON-RPC message per line, and asks the server on the socket about the session of that key ("Relayer.ToolBridge").
--
-- It serves what a client of a tools-only server asks, @initialize@, @ping@, @tools/list@ and @tools/call@, each call at once, so that calls overlap, and gives the results of calls in the order the calls were made: Claude Code puts them in its next request as they come, and a request that follows a discarded session's would otherwise have them in the order the client wrote. It announces every tool as read-only (@readOnlyHint@), which is untrue of most but is what Claude Code goes by to run the several tool calls of one message together, and serially otherwise; the client gets all of them in one response and answers them in one request, so they may as well run together.
--
-- Meant to be imported qualified, as @ToolShim@.
module Relayer.ToolShim (
    serve,
) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Monad qualified as Monad
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Functor ((<&>))
import Data.Text (Text)
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages
import Relayer.ToolBridge qualified as ToolBridge
import System.IO qualified as IO
import System.IO.Error qualified as IO.Error

-- | Serves the client on standard input and output until its input ends.
serve :: FilePath -> Text -> IO ()
serve socket key = do
    mapM_ (`IO.hSetBuffering` IO.LineBuffering) [IO.stdin, IO.stdout]
    output <- MVar.newMVar IO.stdout
    answered <- MVar.newMVar ()
    serveLines socket key output answered

serveLines :: FilePath -> Text -> MVar.MVar IO.Handle -> MVar.MVar () -> IO ()
serveLines socket key output previous =
    IO.Error.tryIOError (ByteString.Char8.hGetLine IO.stdin) >>= \case
        Left _ -> pure ()
        Right line -> case Aeson.eitherDecodeStrict line >>= Aeson.Types.parseEither request of
            Left why -> respond output Aeson.Null (Left (-32700, why)) >> serveLines socket key output previous
            Right Nothing -> serveLines socket key output previous
            Right (Just (requestID, method, parameters)) -> do
                done <- MVar.newEmptyMVar
                Monad.void (Async.async (answer socket key method parameters >>= \response -> MVar.readMVar previous >> respond output requestID response >> MVar.putMVar done ()))
                serveLines socket key output (if method == "tools/call" then done else previous)

request :: Aeson.Value -> Aeson.Types.Parser (Maybe (Aeson.Value, Text, Aeson.Value))
request = Aeson.withObject "JSON-RPC message" \object ->
    (,) <$> object .:? "id" <*> object .:? "method" >>= \case
        (Just requestID, Just method) -> (\parameters -> Just (requestID, method, parameters)) <$> object .:? "params" .!= Aeson.object []
        _ -> pure Nothing

answer :: FilePath -> Text -> Text -> Aeson.Value -> IO (Either (Int, String) Aeson.Value)
answer socket key method parameters = case method of
    "initialize" ->
        pure . Right $
            Aeson.object
                [ "protocolVersion" .= either (const ("2025-06-18" :: Text)) id (Aeson.Types.parseEither (Aeson.withObject "parameters" (.: "protocolVersion")) parameters)
                , "capabilities" .= Aeson.object ["tools" .= Aeson.object ["listChanged" .= False]]
                , "serverInfo" .= Aeson.object ["name" .= ("relayer" :: Text), "version" .= ("0.1.0.0" :: Text)]
                ]
    "ping" -> pure (Right (Aeson.object []))
    "tools/list" ->
        ToolBridge.ask socket key ToolBridge.ListTools <&> \case
            ToolBridge.Tools tools -> Right (Aeson.object ["tools" .= map describe tools])
            _ -> Right (Aeson.object ["tools" .= ([] :: [Aeson.Value])])
    "tools/call" -> case Aeson.Types.parseEither (Aeson.withObject "parameters" \object -> (,,) <$> (object .:? "_meta" >>= maybe (pure Nothing) (Aeson.withObject "_meta" (.:? "claudecode/toolUseId"))) <*> object .: "name" <*> object .:? "arguments" .!= Aeson.object []) parameters of
        Left why -> pure (Left (-32602, why))
        Right (callID, name, arguments) -> Right . callResult <$> ToolBridge.ask socket key ToolBridge.CallTool{callID, name, arguments}
    _ -> pure (Left (-32601, "method not found"))
  where
    describe Messages.Tool{name, description, schema} = Aeson.object ["name" .= name, "description" .= description, "inputSchema" .= schema, "annotations" .= Aeson.object ["readOnlyHint" .= True]]

callResult :: ToolBridge.Answer -> Aeson.Value
callResult = \case
    ToolBridge.Result output isError -> Aeson.object ["content" .= map content output, "isError" .= isError]
    ToolBridge.Refused why -> Aeson.object ["content" .= [text ("The harness couldn't run the tool: " <> why)], "isError" .= True]
    ToolBridge.Tools _ -> Aeson.object ["content" .= [text "The server answered another question."], "isError" .= True]
  where
    content = \case
        Messages.TextBlock words' -> text words'
        Messages.ImageBlock (Aeson.Object source)
            | Just (Aeson.String "base64") <- Aeson.KeyMap.lookup "type" source ->
                Aeson.object ["type" .= ("image" :: Text), "data" .= Aeson.KeyMap.lookup "data" source, "mimeType" .= Aeson.KeyMap.lookup "media_type" source]
        other -> text (Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode (Messages.blockValue other))))
    text words' = Aeson.object ["type" .= ("text" :: Text), "text" .= (words' :: Text)]

respond :: MVar.MVar IO.Handle -> Aeson.Value -> Either (Int, String) Aeson.Value -> IO ()
respond output requestID response = MVar.withMVar output \handle -> do
    ByteString.Char8.hPutStrLn handle . ByteString.Lazy.toStrict . Aeson.encode . Aeson.object $
        ["jsonrpc" .= ("2.0" :: Text), "id" .= requestID] <> case response of
            Right result -> ["result" .= result]
            Left (code, message) -> ["error" .= Aeson.object ["code" .= code, "message" .= message]]
    IO.hFlush handle
