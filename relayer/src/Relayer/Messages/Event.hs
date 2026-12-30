-- | The events of a streamed Messages response, kept as the API writes them, and what a response's events add up to.
--
-- Meant to be imported qualified, as @Event@.
module Relayer.Messages.Event (
    Event (..),
    errorEvent,
    messageStart,
    blockStart,
    blockDelta,
    blockStop,
    messageEnd,
    render,
    Reply,
    emptyReply,
    accumulate,
    stopped,
    stopReason,
    replyContent,
    replyMessage,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Messages qualified as Messages

-- | An event: its type, and the JSON object it is, whose @type@ is the same.
data Event = Event {name :: Text, body :: Aeson.Value}
    deriving (Eq, Show)

-- | The event that ends a stream the API can't finish, with its error's type and message.
errorEvent :: Text -> Text -> Event
errorEvent kind message = typed "error" ["error" .= Aeson.object ["type" .= kind, "message" .= message]]

typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Event
typed name fields = Event{name, body = Aeson.object (("type" .= name) : fields)}

-- | The first event of a message of the model's, with the message's id. Its @usage@ is empty: the last events have it.
messageStart :: Text -> Text -> Event
messageStart model identifier =
    typed
        "message_start"
        [ "message"
            .= Aeson.object
                [ "id" .= identifier
                , "type" .= ("message" :: Text)
                , "role" .= ("assistant" :: Text)
                , "model" .= model
                , "content" .= ([] :: [Aeson.Value])
                , "stop_reason" .= Aeson.Null
                , "stop_sequence" .= Aeson.Null
                , "usage" .= Aeson.object []
                ]
        ]

-- | The block of that index starts, as the JSON says.
blockStart :: Int -> Aeson.Value -> Event
blockStart index block = typed "content_block_start" ["index" .= index, "content_block" .= block]

-- | More of the block of that index.
blockDelta :: Int -> Aeson.Value -> Event
blockDelta index delta = typed "content_block_delta" ["index" .= index, "delta" .= delta]

-- | The block of that index is whole.
blockStop :: Int -> Event
blockStop index = typed "content_block_stop" ["index" .= index]

-- | The events that end a message, with why the model stopped and the @usage@ object.
messageEnd :: Text -> Aeson.Value -> [Event]
messageEnd reason usage = [typed "message_delta" ["delta" .= Aeson.object ["stop_reason" .= reason, "stop_sequence" .= Aeson.Null], "usage" .= usage], typed "message_stop" []]

-- | The event as a server-sent event.
render :: Event -> ByteString.ByteString
render Event{name, body} = "event: " <> Text.Encoding.encodeUtf8 name <> "\ndata: " <> ByteString.Lazy.toStrict (Aeson.encode body) <> "\n\n"

-- | What the events of one message have added up to so far.
data Reply = Reply
    { start :: Maybe Aeson.Object
    , blocks :: IntMap.IntMap Aeson.Object
    , partialInputs :: IntMap.IntMap Text
    , ended :: Aeson.Object
    , usage :: Aeson.Object
    , finished :: Bool
    }

-- | A message with no event yet.
emptyReply :: Reply
emptyReply = Reply{start = Nothing, blocks = mempty, partialInputs = mempty, ended = mempty, usage = mempty, finished = False}

-- | Adds an event of the message.
accumulate :: Event -> Reply -> Reply
accumulate Event{name, body = Aeson.Object event} reply = case name of
    "message_start" | Just (Aeson.Object message) <- Aeson.KeyMap.lookup "message" event -> reply{start = Just message}
    "content_block_start"
        | Just index <- indexOf, Just (Aeson.Object block) <- Aeson.KeyMap.lookup "content_block" event -> reply{blocks = IntMap.insert index block reply.blocks}
    "content_block_delta" | Just index <- indexOf, Just (Aeson.Object delta) <- Aeson.KeyMap.lookup "delta" event -> delta' index delta
    "message_delta" ->
        reply
            { ended = Maybe.fromMaybe mempty (objectOf "delta") <> reply.ended
            , usage = Maybe.fromMaybe mempty (objectOf "usage") <> reply.usage
            }
    "message_stop" -> reply{finished = True}
    _ -> reply
  where
    indexOf = case Aeson.KeyMap.lookup "index" event of
        Just value -> Aeson.Types.parseMaybe Aeson.parseJSON value
        Nothing -> Nothing
    objectOf key = case Aeson.KeyMap.lookup key event of
        Just (Aeson.Object object) -> Just object
        _ -> Nothing
    delta' index delta = case Aeson.KeyMap.lookup "type" delta of
        Just "text_delta" -> grow index "text" "text" delta
        Just "thinking_delta" -> grow index "thinking" "thinking" delta
        Just "signature_delta" -> grow index "signature" "signature" delta
        Just "input_json_delta" -> case Aeson.KeyMap.lookup "partial_json" delta of
            Just (Aeson.String more) -> reply{partialInputs = IntMap.insertWith (flip (<>)) index more reply.partialInputs}
            _ -> reply
        _ -> reply
    grow index field deltaField delta = case Aeson.KeyMap.lookup deltaField delta of
        Just (Aeson.String more) -> reply{blocks = IntMap.adjust (\block -> Aeson.KeyMap.insert (Aeson.Key.fromText field) (Aeson.String (textOr (Aeson.KeyMap.lookup (Aeson.Key.fromText field) block) <> more)) block) index reply.blocks}
        _ -> reply
    textOr = \case
        Just (Aeson.String text) -> text
        _ -> ""
accumulate _ reply = reply

-- | Whether the message's @message_stop@ came.
stopped :: Reply -> Bool
stopped reply = reply.finished

-- | Why the model stopped, once @message_delta@ says.
stopReason :: Reply -> Maybe Text
stopReason reply = case Aeson.KeyMap.lookup "stop_reason" reply.ended of
    Just (Aeson.String reason) -> Just reason
    _ -> Nothing

completed :: Reply -> [Aeson.Value]
completed reply = [Aeson.Object (withInput index block) | (index, block) <- IntMap.toAscList reply.blocks]
  where
    withInput index block
        | Aeson.KeyMap.lookup "type" block == Just "tool_use" =
            Aeson.KeyMap.insert "input" (Maybe.fromMaybe (Aeson.object []) (IntMap.lookup index reply.partialInputs >>= decodeInput)) block
        | otherwise = block
    decodeInput text
        | Text.null text = Just (Aeson.object [])
        | otherwise = Aeson.decodeStrict (Text.Encoding.encodeUtf8 text)

-- | The blocks the message has so far.
replyContent :: Reply -> [Messages.Block]
replyContent reply = Maybe.mapMaybe (Aeson.Types.parseMaybe Aeson.parseJSON) (completed reply)

-- | The message as a non-streaming response gives it.
replyMessage :: Reply -> Maybe Aeson.Value
replyMessage reply = (\message -> Aeson.Object (Aeson.KeyMap.insert "content" (Aeson.toJSON (completed reply)) (Aeson.KeyMap.insert "usage" (Aeson.Object (reply.usage <> usageOf message)) (reply.ended <> message)))) <$> reply.start
  where
    usageOf message = case Aeson.KeyMap.lookup "usage" message of
        Just (Aeson.Object usage) -> usage
        _ -> mempty
