-- | The model API on a local port, which Claude Code is pointed at with @ANTHROPIC_BASE_URL@. It answers each request to @/v1/messages@ with the next reply it is given, streamed, and keeps what it was asked.
module FakeAPI (
    Reply (..),
    Block,
    FakeAPI (..),
    withFakeAPI,
    message,
    textBlock,
    toolBlock,
    callBlock,
    thinkingBlock,
    refusal,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe qualified as Maybe
import Data.String qualified as String
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import GHC.Clock qualified as Clock
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Numeric qualified

-- | What the API answers: the events of the stream, each with its name, after the delay (in microseconds) before the first of them, or a status with an error's JSON instead. A reply that is cut after some events ends the connection there. The @headers@ are added to the response's.
data Reply = Reply {delay :: Int, events :: [(Text, Aeson.Value)], cutAfter :: Maybe Int, failure :: Maybe (Int, Aeson.Value), headers :: [(Text, Text)]}

-- | A content block of a message: how it starts, and the deltas that fill it.
type Block = (Aeson.Value, [Aeson.Value])

-- | A model API on this machine: its address, and the requests it has had, oldest first, as JSON, as the bytes of their bodies, as the betas that they ask for and as when each arrived ("GHC.Clock.getMonotonicTime").
data FakeAPI = FakeAPI {baseURL :: Text, received :: IO [Aeson.Value], receivedBodies :: IO [ByteString.ByteString], receivedBetas :: IO [[Text]], arrived :: IO [Double]}

-- | Runs the action with an API that gives the replies in turn, and a plain "ok" once they run out. Each reply is a message of an id of its own, as the API's are: Claude Code merges the messages of one id.
withFakeAPI :: [Reply] -> (FakeAPI -> IO a) -> IO a
withFakeAPI replies action = do
    waiting <- STM.newTVarIO replies
    asked <- STM.newTVarIO []
    let settings = Warp.setOnException (\_ _ -> pure ()) Warp.defaultSettings
    Warp.testWithApplicationSettings settings (pure (application waiting asked)) \port ->
        action FakeAPI{baseURL = "http://127.0.0.1:" <> Text.pack (show port), received = map (Maybe.fromMaybe Aeson.Null . Aeson.decodeStrict . (.body)) . reverse <$> STM.readTVarIO asked, receivedBodies = map (.body) . reverse <$> STM.readTVarIO asked, receivedBetas = map (.betas) . reverse <$> STM.readTVarIO asked, arrived = map (.at) . reverse <$> STM.readTVarIO asked}

data Asked = Asked {at :: Double, betas :: [Text], body :: ByteString.ByteString}

application :: STM.TVar [Reply] -> STM.TVar [Asked] -> Wai.Application
application waiting asked request respond = do
    body <- Wai.strictRequestBody request
    now <- Clock.getMonotonicTime
    case Wai.pathInfo request of
        ["v1", "messages"] -> do
            reply <- STM.atomically do
                STM.modifyTVar' asked (Asked{at = now, betas = [beta | ("anthropic-beta", value) <- Wai.requestHeaders request, beta <- Text.splitOn "," (Text.Encoding.decodeUtf8 value)], body = ByteString.Lazy.toStrict body} :)
                number <- length <$> STM.readTVar asked
                STM.readTVar waiting >>= \case
                    next : rest -> numbered number next <$ STM.writeTVar waiting rest
                    [] -> pure (numbered number (message "end_turn" [textBlock "ok"]))
            Concurrent.threadDelay reply.delay
            let extra = [(String.fromString (Text.unpack name), Text.Encoding.encodeUtf8 value) | (name, value) <- reply.headers]
            let streamed = Wai.responseStream HTTP.Types.status200 (("content-type", "text/event-stream") : extra) \write flush ->
                    Monad.forM_ reply.events \event -> write (Builder.byteString (encodeEvent event)) >> flush
                cut count = Wai.responseRaw (\_ send -> send "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\ntransfer-encoding: chunked\r\n\r\n" >> Monad.forM_ (take count reply.events) (send . chunked . encodeEvent) >> Concurrent.threadDelay 500000) streamed
            respond case reply.failure of
                Just (code, error') -> Wai.responseLBS (HTTP.Types.mkStatus code "") (("content-type", "application/json") : extra) (Aeson.encode error')
                Nothing -> maybe streamed cut reply.cutAfter
        _ -> respond (Wai.responseLBS HTTP.Types.status404 [] ByteString.Lazy.empty)

numbered :: Int -> Reply -> Reply
numbered number reply = reply{events = [(name, withID payload) | (name, payload) <- reply.events]}
  where
    withID = \case
        Aeson.Object object | Just (Aeson.Object inner) <- Aeson.KeyMap.lookup "message" object -> Aeson.Object (Aeson.KeyMap.insert "message" (Aeson.Object (Aeson.KeyMap.insert "id" (Aeson.String ("msg_" <> Text.pack (show number))) inner)) object)
        other -> other

encodeEvent :: (Text, Aeson.Value) -> ByteString.ByteString
encodeEvent (name, payload) = Text.Encoding.encodeUtf8 ("event: " <> name <> "\ndata: ") <> ByteString.Lazy.toStrict (Aeson.encode payload) <> "\n\n"

chunked :: ByteString.ByteString -> ByteString.ByteString
chunked bytes = ByteString.Char8.pack (Numeric.showHex (ByteString.length bytes) "\r\n") <> bytes <> "\r\n"

-- | A reply that is a message of the blocks, stopped for the reason.
message :: Text -> [Block] -> Reply
message stopReason blocks = Reply{delay = 0, cutAfter = Nothing, failure = Nothing, headers = [], events = [start] <> concat (zipWith blockEvents [0 :: Int ..] blocks) <> [finish, stop]}
  where
    object kind fields = Aeson.object (("type" .= (kind :: Text)) : fields)
    start = ("message_start", object "message_start" ["message" .= Aeson.object ["id" .= ("msg_1" :: Text), "type" .= ("message" :: Text), "role" .= ("assistant" :: Text), "model" .= ("claude-haiku-5-5" :: Text), "content" .= ([] :: [Aeson.Value]), "stop_reason" .= Aeson.Null, "stop_sequence" .= Aeson.Null, "usage" .= Aeson.object ["input_tokens" .= (5 :: Int), "output_tokens" .= (1 :: Int)]]])
    blockEvents index (opening, deltas) =
        [("content_block_start", object "content_block_start" ["index" .= index, "content_block" .= opening])]
            <> [("content_block_delta", object "content_block_delta" ["index" .= index, "delta" .= delta]) | delta <- deltas]
            <> [("content_block_stop", object "content_block_stop" ["index" .= index])]
    finish = ("message_delta", object "message_delta" ["delta" .= Aeson.object ["stop_reason" .= stopReason, "stop_sequence" .= Aeson.Null], "usage" .= Aeson.object ["output_tokens" .= (2 :: Int)]])
    stop = ("message_stop", object "message_stop" [])

-- | A reply that is an HTTP error of that status, of that type, with that message.
refusal :: Int -> Text -> Text -> Reply
refusal code kind words' = Reply{delay = 0, events = [], cutAfter = Nothing, headers = [], failure = Just (code, Aeson.object ["type" .= ("error" :: Text), "error" .= Aeson.object ["type" .= kind, "message" .= words']])}

-- | A block of text.
textBlock :: Text -> Block
textBlock text = (Aeson.object ["type" .= ("text" :: Text), "text" .= ("" :: Text)], [Aeson.object ["type" .= ("text_delta" :: Text), "text" .= text]])

-- | A call of a tool that doesn't exist, which Claude Code answers with an error of its own.
toolBlock :: Text -> Block
toolBlock name = (Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("toolu_01" :: Text), "name" .= name, "input" .= Aeson.object []], [Aeson.object ["type" .= ("input_json_delta" :: Text), "partial_json" .= ("{}" :: Text)]])

-- | A call of the tool with that id and name, whose input is the JSON text.
callBlock :: Text -> Text -> Text -> Block
callBlock callID name input = (Aeson.object ["type" .= ("tool_use" :: Text), "id" .= callID, "name" .= name, "input" .= Aeson.object []], [Aeson.object ["type" .= ("input_json_delta" :: Text), "partial_json" .= input]])

-- | A block of thinking.
thinkingBlock :: Block
thinkingBlock = (Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= ("" :: Text), "signature" .= ("" :: Text)], [Aeson.object ["type" .= ("thinking_delta" :: Text), "thinking" .= ("hm" :: Text)], Aeson.object ["type" .= ("signature_delta" :: Text), "signature" .= ("EqQBCgIYAhIM" :: Text)]])
