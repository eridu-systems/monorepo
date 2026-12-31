-- | Discord, faked on a local port, after its documentation. It has the HTTP API's routes that Haskcord uses, with Discord's statuses and error bodies, and the gateway's HELLO, IDENTIFY, READY, heartbeats, dispatches, RESUME and the close codes. No test reaches the real Discord or holds a real token, and the fake does only what Discord's documentation says.
--
-- Its world is one guild, with a role the bot has, a custom emoji, and channels of each kind, some the bot can't see or send to; the bot, and two people; and one other guild. Messages people send are dispatched as Discord would, with their mentions read from their markup, and their attachments served as Discord's CDN serves them, to anyone with their URL.
module FakeDiscord (
    FakeDiscord,
    withFakeDiscord,
    accountOn,
    alice,
    bob,
    guild,
    general,
    random,
    plans,
    forumWebhookURL,
    isArchived,
    NewAttachment (..),
    sendWithAttachments,
    expireURLs,
    RecordedRequest (..),
    requests,
    identifies,
    resumes,
    messagesIn,
    sendAs,
    replyAs,
    forwardAs,
    pinAs,
    noticeAs,
    dmChannelOf,
    dispatch,
    scriptResponses,
    refuseConnections,
    withholdHello,
    leaveStarts,
    withholdGuild,
    announceGuild,
    waitForDisconnection,
    askToReconnect,
    invalidateSession,
    closeGateway,
    stopAcknowledging,
    waitForGateway,
    waitUntil,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bits ((.|.))
import Data.Bits qualified as Bits
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Coerce qualified as Coerce
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Sequence ((|>))
import Data.Sequence qualified as Sequence
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.Read qualified as Text.Read
import Data.Time qualified as Time
import Data.Word qualified as Word
import Haskcord.Internal.Directory (sendMessages, sendMessagesInThreads, viewChannel)
import Haskcord.Internal.Object
import Haskcord.Internal.Rest qualified as Rest
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.WebSockets qualified as Wai.WebSockets
import Network.Wai.Parse qualified as Wai.Parse
import Network.WebSockets qualified as WebSockets
import System.Directory qualified as Directory
import System.FilePath ((</>))
import Test.Tasty.HUnit (assertFailure)

-- | The token of the bot in the tests' config files.
fakeToken :: Text.Text
fakeToken = "fake-token-of-the-tests"

-- | The bot's user and two others.
botUser, alice, bob :: User
botUser = User{id = UserID 100, username = "agent", globalName = Nothing, bot = Just True}
alice = User{id = UserID 201, username = "alice", globalName = Nothing, bot = Nothing}
bob = User{id = UserID 202, username = "bob", globalName = Just "Robert", bot = Nothing}

members :: [Member]
members =
    [ Member{user = Just botUser, nick = Nothing, roles = [botRole]}
    , Member{user = Just alice, nick = Just "Ali", roles = []}
    , Member{user = Just bob, nick = Nothing, roles = [otherRole]}
    ]

-- | The fake guild.
guild :: GuildID
guild = GuildID 300

-- | Of the guild's channels, those the bot can send to: text channels, a voice channel, an announcement channel and a thread.
general, random, voice, announcements, plans :: ChannelID
general = ChannelID 310
random = ChannelID 311
voice = ChannelID 313
announcements = ChannelID 315
plans = ChannelID 318

-- | A forum, whose messages are all in its threads.
tasks :: ChannelID
tasks = ChannelID 340

-- | A channel of another guild the bot is in, which the tests' configs leave out.
-- | The bot's role and another.
botRole, otherRole :: RoleID
botRole = RoleID 320
otherRole = RoleID 321

-- | The guild's custom emoji.
blobEmoji :: EmojiID
blobEmoji = EmojiID 330

guildObject :: Guild
guildObject =
    Guild
        { id = guild
        , name = "Fake Guild"
        , ownerID = alice.id
        , roles =
            [ Role{id = RoleID 300, name = "@everyone", permissions = viewChannel .|. sendMessages .|. sendMessagesInThreads}
            , Role{id = botRole, name = "helpers", permissions = Bits.zeroBits}
            , Role{id = otherRole, name = "others", permissions = Bits.zeroBits}
            ]
        , emojis = [Emoji{id = Just blobEmoji, name = Just "blob", animated = Just False}]
        }

guildChannelObjects :: [Channel]
guildChannelObjects =
    [ guildChannel general 0 "general" Nothing Nothing []
    , guildChannel random 0 "random" Nothing (Just "anything goes") []
    , guildChannel (ChannelID 312) 4 "a category" Nothing Nothing []
    , guildChannel voice 2 "voice" Nothing Nothing []
    , guildChannel secret 0 "secret" Nothing Nothing [overwrite (RoleID 300) viewChannel]
    , guildChannel announcements 5 "announcements" Nothing Nothing [overwrite (RoleID 300) sendMessages, (overwrite botRole Bits.zeroBits){allow = sendMessages}]
    , guildChannel (ChannelID 316) 0 "read-only" Nothing Nothing [overwrite (RoleID 300) sendMessages]
    , guildChannel (ChannelID 317) 0 "muted" Nothing Nothing [(overwrite botRole Bits.zeroBits){allow = sendMessages}, overwrite botUser.id sendMessages]
    , guildChannel tasks 15 "tasks" Nothing Nothing []
    ]
  where
    overwrite :: (Coerce.Coercible id Word.Word64) => id -> Permissions -> Overwrite
    overwrite target denied =
        Overwrite{id = Snowflake (Coerce.coerce target), type_ = if Coerce.coerce target == (Coerce.coerce botUser.id :: Word.Word64) then MemberOverwrite else RoleOverwrite, allow = Bits.zeroBits, deny = denied}

activeThreads :: [Channel]
activeThreads = [guildChannel plans 11 "plans" (Just general) Nothing [], guildChannel (ChannelID 319) 11 "hidden" (Just secret) Nothing []]

secret :: ChannelID
secret = ChannelID 314

guildChannel :: ChannelID -> Int -> Text.Text -> Maybe ChannelID -> Maybe Text.Text -> [Overwrite] -> Channel
guildChannel channelID kind name parentID topic overwrites =
    Channel{id = channelID, type_ = ChannelType kind, name = Just name, guildID = Just guild, parentID, topic, permissionOverwrites = Just overwrites, lastMessageID = Nothing, recipients = Nothing}

-- | A file someone attaches, which the fake serves at the attachment's URL while it's on the CDN, as Discord's attachments are until they expire.
data NewAttachment = NewAttachment {filename :: Text.Text, contentType :: Maybe Text.Text, bytes :: ByteString.Lazy.ByteString, pixels :: Maybe (Int, Int), onCdn :: Bool}
    deriving (Eq, Show)

-- | A REST request that the fake got.
data RecordedRequest = RecordedRequest {method :: HTTP.Types.Method, path :: [Text.Text], query :: [(Text.Text, Text.Text)], body :: Maybe Aeson.Value, files :: [(Text.Text, NewAttachment)]}
    deriving (Eq, Show)

data Gateway = Gateway {connection :: WebSockets.Connection, writer :: MVar.MVar ()}

data FakeState = FakeState
    { nextID :: Word.Word64
    , messages :: Map.Map ChannelID (Sequence.Seq MessageObject)
    , threadChannels :: Map.Map ChannelID Channel
    , archived :: Set.Set ChannelID
    , dmChannels :: Map.Map UserID ChannelID
    , attachmentFiles :: Map.Map [Text.Text] ByteString.Lazy.ByteString
    , recorded :: Sequence.Seq RecordedRequest
    , scripted :: Map.Map (HTTP.Types.Method, [Text.Text]) [Maybe (Int, Aeson.Value)]
    , dispatched :: Sequence.Seq (Int, Text.Text, Aeson.Value)
    , session :: Maybe Text.Text
    , identified :: [Aeson.Value]
    , resumed :: [Aeson.Value]
    , acknowledging :: Bool
    , refusing :: Bool
    , withholdingHello :: Bool
    , withholdingGuild :: Bool
    , sessionStarts :: Int
    }

-- | Discord on this machine: its REST API and gateway.
data FakeDiscord = FakeDiscord {port :: Warp.Port, state :: STM.TVar FakeState, gateway :: STM.TVar (Maybe Gateway), heartbeatInterval :: Int}

-- | The fake, its gateway asking for a heartbeat at the interval in milliseconds, for as long as the action runs.
withFakeDiscord :: Int -> (FakeDiscord -> IO a) -> IO a
withFakeDiscord heartbeatInterval action = do
    state <- STM.newTVarIO initialState
    gateway <- STM.newTVarIO Nothing
    portVariable <- MVar.newEmptyMVar
    let fake port = FakeDiscord{port, state, gateway, heartbeatInterval}
    Warp.testWithApplication
        (pure \request respond -> MVar.readMVar portVariable >>= \port -> Wai.WebSockets.websocketsOr WebSockets.defaultConnectionOptions (gatewayApp (fake port)) (restApp (fake port)) request respond)
        \port -> MVar.putMVar portVariable port >> action (fake port)
  where
    initialState =
        FakeState
            { nextID = 1000
            , messages = Map.empty
            , threadChannels = Map.empty
            , archived = Set.empty
            , dmChannels = Map.empty
            , attachmentFiles = Map.empty
            , recorded = Sequence.empty
            , scripted = Map.empty
            , dispatched = Sequence.empty
            , session = Nothing
            , identified = []
            , resumed = []
            , acknowledging = True
            , refusing = False
            , withholdingHello = False
            , withholdingGuild = False
            , sessionStarts = 1000
            }

-- | How the bot reaches the fake, its token in a file in the directory, in the fake's guild.
accountOn :: FakeDiscord -> FilePath -> IO Rest.Account
accountOn fake directory = do
    let tokenFile = directory </> "discord-token"
    Directory.createDirectoryIfMissing True directory
    writeFile tokenFile (Text.unpack fakeToken <> "\n")
    pure (Rest.account tokenFile){Rest.api = baseURL fake <> "/api/v10"}

baseURL :: FakeDiscord -> Text.Text
baseURL fake = "http://127.0.0.1:" <> Text.pack (show fake.port)

-- | The URL of a webhook of 'tasks'.
forumWebhookURL :: FakeDiscord -> Text.Text
forumWebhookURL fake = baseURL fake <> "/api/v10/webhooks/351/secret-token"

webhookChannel :: [Text.Text] -> Maybe ChannelID
webhookChannel = \case
    ["webhooks", "350", "secret-token"] -> Just general
    ["webhooks", "351", "secret-token"] -> Just tasks
    _ -> Nothing

-- | Whether the thread was archived and nobody has written in it since.
isArchived :: FakeDiscord -> ChannelID -> IO Bool
isArchived fake thread = Set.member thread . (.archived) <$> STM.readTVarIO fake.state

-- | The REST requests so far.
requests :: FakeDiscord -> IO [RecordedRequest]
requests fake = Foldable.toList . (.recorded) <$> STM.readTVarIO fake.state

-- | The gateway's identifies and its resumes so far.
identifies, resumes :: FakeDiscord -> IO [Aeson.Value]
identifies fake = reverse . (.identified) <$> STM.readTVarIO fake.state
resumes fake = reverse . (.resumed) <$> STM.readTVarIO fake.state

-- | The messages of the channel.
messagesIn :: FakeDiscord -> ChannelID -> IO [MessageObject]
messagesIn fake channel = maybe [] Foldable.toList . Map.lookup channel . (.messages) <$> STM.readTVarIO fake.state

-- | The next requests with the method and path, after those scripted before, get the statuses and bodies given, in order, instead of what the fake would answer, or for a 'Nothing', what it would.
scriptResponses :: FakeDiscord -> HTTP.Types.Method -> [Text.Text] -> [Maybe (Int, Aeson.Value)] -> IO ()
scriptResponses fake method path responses =
    STM.atomically (STM.modifyTVar' fake.state \current -> current{scripted = Map.insertWith (flip (<>)) (method, path) responses current.scripted})

-- | From now on, the bot may identify so many times of 1000 in the next 1000 seconds.
leaveStarts :: FakeDiscord -> Int -> IO ()
leaveStarts fake sessionStarts = STM.atomically (STM.modifyTVar' fake.state \current -> current{sessionStarts})

-- | Makes the gateway accept the next connection and stay silent on it, as a network dropping replies would.
withholdHello :: FakeDiscord -> IO ()
withholdHello fake = STM.atomically (STM.modifyTVar' fake.state \current -> current{withholdingHello = True})

-- | Makes the gateway refuse connections, as when Discord is down.
refuseConnections :: FakeDiscord -> Bool -> IO ()
refuseConnections fake refusing = STM.atomically (STM.modifyTVar' fake.state \current -> current{refusing})

-- | Waits until the gateway client is gone.
waitForDisconnection :: FakeDiscord -> IO ()
waitForDisconnection fake = waitUntil "the bot off the gateway" (Maybe.isNothing <$> STM.readTVarIO fake.gateway)

-- | Waits until the bot has identified or resumed on a connection still open.
waitForGateway :: FakeDiscord -> IO ()
waitForGateway fake = waitUntil "the bot on the gateway" (Maybe.isJust <$> STM.readTVarIO fake.gateway)

-- * The world

newID :: STM.TVar FakeState -> STM.STM Word.Word64
newID state = STM.stateTVar state \current -> (current.nextID, current{nextID = current.nextID + 1})

newMessageID :: STM.TVar FakeState -> Time.UTCTime -> STM.STM Word.Word64
newMessageID state now = STM.stateTVar state \current -> let made = max current.nextID (snowflakeAt now) in (made, current{nextID = made + 1})

guildOf :: FakeState -> ChannelID -> Maybe GuildID
guildOf current channel
    | channel `elem` ((.id) <$> guildChannelObjects <> activeThreads) || Map.member channel current.threadChannels = Just guild
    | otherwise = Nothing

channelExists :: FakeState -> ChannelID -> Bool
channelExists current channel = Maybe.isJust (guildOf current channel) || channel `elem` Map.elems current.dmChannels

-- | The direct message channel with the user.
dmChannelOf :: FakeDiscord -> UserID -> IO ChannelID
dmChannelOf fake user = STM.atomically (dmChannelIn fake.state user)

dmChannelIn :: STM.TVar FakeState -> UserID -> STM.STM ChannelID
dmChannelIn state user =
    Map.lookup user . (.dmChannels) <$> STM.readTVar state >>= \case
        Just channel -> pure channel
        Nothing -> do
            channel <- ChannelID <$> newID state
            STM.modifyTVar' state \current -> current{dmChannels = Map.insert user channel current.dmChannels}
            pure channel

data Referring = Unreferring | Replying MessageObject Bool | PinNotice MessageObject | Notice Int

newMessage :: STM.TVar FakeState -> Time.UTCTime -> User -> ChannelID -> Text.Text -> Referring -> STM.STM MessageObject
newMessage state now author channel content referring = do
    messageID <- MessageID <$> newMessageID state now
    current <- STM.readTVar state
    let mentioned = [user | user <- [botUser, alice, bob], let UserID word = user.id, any (`Text.isInfixOf` content) ["<@" <> showText word <> ">", "<@!" <> showText word <> ">"]]
        pinged = [referenced.author | Replying referenced True <- [referring]]
        referenceTo referenced = MessageReference{type_ = Nothing, messageID = Just referenced.id, channelID = Just referenced.channelID}
    pure
        MessageObject
            { id = messageID
            , type_ = MessageType case referring of
                Unreferring -> 0
                Replying _ _ -> 19
                PinNotice _ -> 6
                Notice kind -> kind
            , channelID = channel
            , guildID = guildOf current channel
            , author
            , member = Nothing
            , content
            , timestamp = now
            , editedTimestamp = Nothing
            , mentionEveryone = "@everyone" `Text.isInfixOf` content
            , mentions = List.nubBy (\a b -> a.id == b.id) (mentioned <> pinged)
            , mentionRoles = [role | role@(RoleID word) <- [botRole, otherRole], ("<@&" <> showText word <> ">") `Text.isInfixOf` content]
            , attachments = []
            , embeds = []
            , stickerItems = Nothing
            , messageReference = case referring of
                Unreferring -> Nothing
                Replying referenced _ -> Just (referenceTo referenced)
                PinNotice pinned -> Just (referenceTo pinned)
                Notice _ -> Nothing
            , referencedMessage = case referring of
                Replying referenced _ -> Just referenced
                _ -> Nothing
            , messageSnapshots = Nothing
            , webhookID = Nothing
            , applicationID = Nothing
            }

storeMessage :: STM.TVar FakeState -> MessageObject -> STM.STM ()
storeMessage state message = STM.modifyTVar' state \current -> current{messages = Map.insertWith (flip (<>)) message.channelID (Sequence.singleton message) current.messages, archived = Set.delete message.channelID current.archived}

findMessage :: FakeState -> ChannelID -> MessageID -> Maybe MessageObject
findMessage current channel message = Map.lookup channel current.messages >>= Foldable.find (\candidate -> candidate.id == message)

-- | A person's message, which Discord stores and dispatches.
sendAs :: FakeDiscord -> User -> ChannelID -> Text.Text -> IO MessageObject
sendAs fake author channel content = do
    now <- Time.getCurrentTime
    message <- STM.atomically (newMessage fake.state now author channel content Unreferring >>= \message -> message <$ storeMessage fake.state message)
    dispatchMessageCreate fake message
    pure message

-- | A person's message with files attached, which Discord's CDN serves from then on.
sendWithAttachments :: FakeDiscord -> User -> ChannelID -> Text.Text -> [NewAttachment] -> IO MessageObject
sendWithAttachments fake author channel content files = do
    now <- Time.getCurrentTime
    message <- STM.atomically do
        message <- newMessage fake.state now author channel content Unreferring
        withAttachments <- attachFiles fake message files
        withAttachments <$ storeMessage fake.state withAttachments
    dispatchMessageCreate fake message
    pure message

attachFiles :: FakeDiscord -> MessageObject -> [NewAttachment] -> STM.STM MessageObject
attachFiles fake message files = do
    attachments <- traverse attach files
    pure message{attachments}
  where
    attach NewAttachment{filename, contentType, bytes, pixels, onCdn} = do
        attachmentID <- newID fake.state
        let path = [snowflakeText message.channelID, showText attachmentID, filename]
            url = baseURL fake <> Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Builder.toLazyByteString (HTTP.Types.encodePathSegments ("attachments" : path))))
        Monad.when onCdn (STM.modifyTVar' fake.state \current -> current{attachmentFiles = Map.insert path bytes current.attachmentFiles})
        pure Attachment{id = AttachmentID attachmentID, filename, size = fromIntegral (ByteString.Lazy.length bytes), url, proxyURL = Text.replace "/attachments/" "/proxied/" url <> "?ex=1", contentType, width = fst <$> pixels, height = snd <$> pixels}

-- | The attachments' URLs so far answer nothing from now on, and the messages have new ones, as Discord gives once the time that a URL is signed for is over.
expireURLs :: FakeDiscord -> IO ()
expireURLs fake = STM.atomically (STM.modifyTVar' fake.state \current -> current{messages = fmap renewed <$> current.messages, attachmentFiles = Map.mapKeys ("renewed" :) current.attachmentFiles})
  where
    renewed message = message{attachments = renewedURL <$> message.attachments, messageSnapshots = fmap (map (\snapshot -> snapshot{message = renewedForward snapshot.message})) message.messageSnapshots}
    renewedForward forwarded = forwarded{forwardedAttachments = renewedURL <$> forwarded.forwardedAttachments}
    renewedURL Attachment{id = attachmentID, filename, size, url, proxyURL, contentType, width, height} = Attachment{id = attachmentID, filename, size, url = Text.replace "/attachments/" "/attachments/renewed/" url, proxyURL = Text.replace "/proxied/" "/proxied/renewed/" proxyURL, contentType, width, height}

-- | A person's reply to the message, pinging its author or not.
replyAs :: FakeDiscord -> User -> MessageObject -> Bool -> Text.Text -> IO MessageObject
replyAs fake author replied ping content = do
    now <- Time.getCurrentTime
    message <- STM.atomically (newMessage fake.state now author replied.channelID content (Replying replied ping) >>= \message -> message <$ storeMessage fake.state message)
    dispatchMessageCreate fake message
    pure message

-- | A person's forward of the message to the channel: a message of no text of its own, which holds the forwarded one's.
forwardAs :: FakeDiscord -> User -> MessageObject -> ChannelID -> IO MessageObject
forwardAs fake author forwarded channel = do
    now <- Time.getCurrentTime
    message <- STM.atomically do
        blank <- newMessage fake.state now author channel "" Unreferring
        let forward =
                blank
                    { messageReference = Just MessageReference{type_ = Just (ReferenceType 1), messageID = Just forwarded.id, channelID = Just forwarded.channelID}
                    , messageSnapshots = Just [MessageSnapshot{message = SnapshotMessage{forwardedContent = forwarded.content, forwardedMentions = forwarded.mentions, forwardedAttachments = forwarded.attachments, forwardedEmbeds = forwarded.embeds, forwardedStickerItems = forwarded.stickerItems}}]
                    }
        forward <$ storeMessage fake.state forward
    dispatchMessageCreate fake message
    pure message

-- | A person's pin of the message, of which Discord posts a notice in its channel, a message of type 6 that references it.
pinAs :: FakeDiscord -> User -> MessageObject -> IO MessageObject
pinAs fake pinner pinned = do
    now <- Time.getCurrentTime
    message <- STM.atomically do
        notice <- newMessage fake.state now pinner pinned.channelID "" (PinNotice pinned)
        notice <$ storeMessage fake.state notice
    dispatchMessageCreate fake message
    pure message

-- | A message of the type that Discord writes itself when the person does something, with what it has as its content.
noticeAs :: FakeDiscord -> User -> ChannelID -> Int -> Text.Text -> IO ()
noticeAs fake author channel kind content = do
    now <- Time.getCurrentTime
    message <- STM.atomically do
        notice <- newMessage fake.state now author channel content (Notice kind)
        notice <$ storeMessage fake.state notice
    dispatchMessageCreate fake message

-- | @MESSAGE_CREATE@, with the author's member in a guild, as the gateway adds it. It returns once the clock is past the millisecond the message's snowflake is of, so that a monitor that starts after it and takes its cursor from the clock never counts the message as one it missed.
dispatchMessageCreate :: FakeDiscord -> MessageObject -> IO ()
dispatchMessageCreate fake message = do
    dispatch fake "MESSAGE_CREATE" case (Aeson.toJSON message, message.guildID) of
        (Aeson.Object object, Just _) -> Aeson.Object (KeyMap.insert "member" (Aeson.toJSON Member{user = Nothing, nick = List.find (\member -> ((.id) <$> member.user) == Just message.author.id) members >>= (\member -> (member :: Member).nick), roles = []}) object)
        (value, _) -> value
    pastItsMillisecond
  where
    MessageID created = message.id
    pastItsMillisecond = do
        now <- Time.getCurrentTime
        Monad.when (snowflakeAt now <= created) (Concurrent.threadDelay 100 >> pastItsMillisecond)

-- * The gateway

-- | Numbers the event and sends it to the bot if it is connected; either way it is kept, for a resume to replay.
dispatch :: FakeDiscord -> Text.Text -> Aeson.Value -> IO ()
dispatch fake name payload = do
    (sequenceNumber, connected) <- STM.atomically do
        current <- STM.readTVar fake.state
        let sequenceNumber = Sequence.length current.dispatched + 1
        STM.writeTVar fake.state current{dispatched = current.dispatched |> (sequenceNumber, name, payload)}
        (sequenceNumber,) <$> STM.readTVar fake.gateway
    mapM_ (\connection -> sendTo connection (dispatchPayload sequenceNumber name payload)) connected

dispatchPayload :: Int -> Text.Text -> Aeson.Value -> Aeson.Value
dispatchPayload sequenceNumber name payload = Aeson.object ["op" .= (0 :: Int), "s" .= sequenceNumber, "t" .= name, "d" .= payload]

sendTo :: Gateway -> Aeson.Value -> IO ()
sendTo Gateway{connection, writer} payload =
    MVar.withMVar writer \() -> Monad.void (Exception.try @WebSockets.ConnectionException (WebSockets.sendTextData connection (Aeson.encode payload)))

-- | From now on, the guild is down when the bot identifies, until it is announced.
withholdGuild :: FakeDiscord -> IO ()
withholdGuild fake = STM.atomically (STM.modifyTVar' fake.state \current -> current{withholdingGuild = True})

announceGuild :: FakeDiscord -> IO ()
announceGuild fake = do
    current <- STM.readTVarIO fake.state
    dispatch fake "GUILD_CREATE" (Aeson.toJSON GuildCreate{guild = guildObject, channels = inGuildCreate current <$> guildChannelObjects, threads = inGuildCreate current <$> activeThreads <> Map.elems current.threadChannels})

-- | Opcode 7: asks the bot to connect again and resume.
askToReconnect :: FakeDiscord -> IO ()
askToReconnect fake = STM.readTVarIO fake.gateway >>= mapM_ \connection -> sendTo connection (Aeson.object ["op" .= (7 :: Int), "d" .= Aeson.Null])

-- | Opcode 9 with @false@: the session can't be resumed.
invalidateSession :: FakeDiscord -> IO ()
invalidateSession fake = do
    STM.atomically (STM.modifyTVar' fake.state \current -> current{session = Nothing})
    STM.readTVarIO fake.gateway >>= mapM_ \connection -> sendTo connection (Aeson.object ["op" .= (9 :: Int), "d" .= False])

-- | Closes the gateway with the code and reason.
closeGateway :: FakeDiscord -> Word.Word16 -> Text.Text -> IO ()
closeGateway fake code reason = STM.readTVarIO fake.gateway >>= mapM_ \Gateway{connection, writer} -> MVar.withMVar writer \() -> WebSockets.sendCloseCode connection code reason

-- | From now on, heartbeats go unacknowledged, as on a connection gone dead.
stopAcknowledging :: FakeDiscord -> IO ()
stopAcknowledging fake = STM.atomically (STM.modifyTVar' fake.state \current -> current{acknowledging = False})

gatewayApp :: FakeDiscord -> WebSockets.ServerApp
gatewayApp fake pending =
    STM.atomically (STM.stateTVar fake.state \current -> (current, current{withholdingHello = False})) >>= \current -> case (current.refusing, current.withholdingHello) of
        (True, _) -> WebSockets.rejectRequest pending "refused"
        (False, True) -> WebSockets.acceptRequest pending >>= \connection -> Monad.void (Exception.try @WebSockets.ConnectionException (Monad.forever (WebSockets.receiveDataMessage connection)))
        (False, False) -> acceptGateway fake pending

acceptGateway :: FakeDiscord -> WebSockets.ServerApp
acceptGateway fake pending = do
    connection <- WebSockets.acceptRequest pending
    writer <- MVar.newMVar ()
    let gateway = Gateway{connection, writer}
    sendTo gateway (Aeson.object ["op" .= (10 :: Int), "d" .= Aeson.object ["heartbeat_interval" .= fake.heartbeatInterval]])
    first <- receivePayload connection
    opened <- case first of
        Just (2, identify) | tokenOf identify == Just fakeToken -> do
            sessionID <- STM.atomically do
                number <- newID fake.state
                let sessionID = "session-" <> showText number
                STM.modifyTVar' fake.state \current -> current{session = Just sessionID, identified = identify : current.identified}
                pure sessionID
            STM.atomically (STM.writeTVar fake.gateway (Just gateway))
            dispatch fake "READY" (Aeson.toJSON Ready{user = botUser, guilds = [GuildGone{id = guild, unavailable = Just True}], sessionID, resumeGatewayURL = "ws://127.0.0.1:" <> showText fake.port})
            withheld <- (.withholdingGuild) <$> STM.readTVarIO fake.state
            Monad.unless withheld (announceGuild fake)
            pure True
        Just (6, resume)
            | tokenOf resume == Just fakeToken -> do
                current <- STM.readTVarIO fake.state
                STM.atomically (STM.modifyTVar' fake.state \state -> state{resumed = resume : state.resumed})
                case (current.session, Aeson.Types.parseMaybe (Aeson.withObject "resume" \object -> (,) <$> object .: "session_id" <*> object .: "seq") resume) of
                    (Just sessionID, Just (resumedID, after :: Maybe Int))
                        | sessionID == resumedID -> do
                            STM.atomically (STM.writeTVar fake.gateway (Just gateway))
                            Foldable.for_ current.dispatched \(sequenceNumber, name, payload) ->
                                Monad.when (sequenceNumber > Maybe.fromMaybe 0 after) (sendTo gateway (dispatchPayload sequenceNumber name payload))
                            dispatch fake "RESUMED" Aeson.Null
                            pure True
                    _ -> False <$ sendTo gateway (Aeson.object ["op" .= (9 :: Int), "d" .= False])
        _ -> False <$ WebSockets.sendCloseCode connection 4004 ("Authentication failed." :: Text.Text)
    Monad.when opened (serve gateway `Exception.finally` STM.atomically (STM.modifyTVar' fake.gateway (\current -> if fmap (.writer) current == Just writer then Nothing else current)))
    drain connection
  where
    tokenOf = Aeson.Types.parseMaybe (Aeson.withObject "payload" (.: "token"))
    serve gateway =
        receivePayload gateway.connection >>= \case
            Just (1, _) -> do
                acknowledging <- (.acknowledging) <$> STM.readTVarIO fake.state
                Monad.when acknowledging (sendTo gateway (Aeson.object ["op" .= (11 :: Int)]))
                serve gateway
            Just _ -> serve gateway
            Nothing -> pure ()
    drain connection = Monad.void (Exception.try @WebSockets.ConnectionException (Monad.forever (WebSockets.receiveDataMessage connection)))

receivePayload :: WebSockets.Connection -> IO (Maybe (Int, Aeson.Value))
receivePayload connection =
    Exception.try @WebSockets.ConnectionException (WebSockets.receiveData connection) >>= \case
        Left _ -> pure Nothing
        Right message -> pure (Aeson.Types.parseMaybe (Aeson.withObject "payload" \object -> (,) <$> object .: "op" <*> object .: "d") =<< Aeson.decode message)

-- * The HTTP API

restApp :: FakeDiscord -> Wai.Application
restApp fake request respond = case Wai.pathInfo request of
    -- Discord's own copies of pictures, in the format and size that the query asks for
    "proxied" : path -> do
        file <- Map.lookup path . (.attachmentFiles) <$> STM.readTVarIO fake.state
        respond case file of
            Just bytes -> Wai.responseLBS HTTP.Types.status200 [] (ByteString.Lazy.fromStrict (Wai.rawQueryString request) <> " " <> bytes)
            Nothing -> Wai.responseLBS HTTP.Types.status404 [] "Not Found"
    "attachments" : path -> do
        file <- Map.lookup path . (.attachmentFiles) <$> STM.readTVarIO fake.state
        respond case file of
            Just bytes -> Wai.responseLBS HTTP.Types.status200 [] bytes
            Nothing -> Wai.responseLBS HTTP.Types.status404 [] "Not Found"
    _ -> apiApp fake request respond

apiApp :: FakeDiscord -> Wai.Application
apiApp fake request respond = do
    (body, files) <-
        if "multipart/form-data" `ByteString.isPrefixOf` Maybe.fromMaybe "" (lookup "Content-Type" (Wai.requestHeaders request))
            then do
                (fields, uploaded) <- Wai.Parse.parseRequestBody Wai.Parse.lbsBackEnd request
                pure
                    ( lookup "payload_json" fields >>= Aeson.decodeStrict
                    , [ (Text.Encoding.decodeUtf8 name, NewAttachment{filename = Text.Encoding.decodeUtf8 (Wai.Parse.fileName info), contentType = Just (Text.Encoding.decodeUtf8 (Wai.Parse.fileContentType info)), bytes = Wai.Parse.fileContent info, pixels = Nothing, onCdn = True})
                      | (name, info) <- uploaded
                      ]
                    )
            else (\raw -> (Aeson.decode raw, [])) <$> Wai.strictRequestBody request
    let method = Wai.requestMethod request
        path = drop 2 (Wai.pathInfo request)
        query = [(Text.Encoding.decodeUtf8 name, maybe "" Text.Encoding.decodeUtf8 value) | (name, value) <- Wai.queryString request]
        authorized = lookup "Authorization" (Wai.requestHeaders request) == Just ("Bot " <> Text.Encoding.encodeUtf8 fakeToken)
    STM.atomically (STM.modifyTVar' fake.state \current -> current{recorded = current.recorded |> RecordedRequest{method, path, query, body, files}})
    scripted <- STM.atomically do
        current <- STM.readTVar fake.state
        case Map.lookup (method, path) current.scripted of
            Just (next : later) -> next <$ STM.writeTVar fake.state current{scripted = Map.insert (method, path) later current.scripted}
            _ -> pure Nothing
    (status, answer) <- case scripted of
        Just response -> pure response
        Nothing
            | not authorized && Maybe.isNothing (webhookChannel path) -> pure (discordError 401 0 "401: Unauthorized")
            | otherwise -> route fake method path query body (snd <$> files)
    respond (Wai.responseLBS (HTTP.Types.mkStatus status "") [("Content-Type", "application/json") | status /= 204] (if status == 204 then "" else Aeson.encode answer))

discordError :: Int -> Int -> Text.Text -> (Int, Aeson.Value)
discordError status code message = (status, Aeson.object ["code" .= code, "message" .= message])

invalidFormBody :: (Int, Aeson.Value)
invalidFormBody = discordError 400 50035 "Invalid Form Body"

route :: FakeDiscord -> HTTP.Types.Method -> [Text.Text] -> [(Text.Text, Text.Text)] -> Maybe Aeson.Value -> [NewAttachment] -> IO (Int, Aeson.Value)
route fake method path query body uploads = do
    now <- Time.getCurrentTime
    current <- STM.readTVarIO fake.state
    let channelAt text = ChannelID <$> number text
        messageAt text = MessageID <$> number text
        content = body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" (.: "content"))
        nameField = body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" (.: "name"))
    case (method, path) of
        ("GET", ["gateway", "bot"]) -> pure (200, Aeson.object ["url" .= ("ws://127.0.0.1:" <> showText fake.port), "shards" .= (1 :: Int), "session_start_limit" .= SessionStarts{total = 1000, remaining = current.sessionStarts, resetAfter = 1000000}])
        ("POST", ["channels", channelText, "typing"])
            | Just channel <- channelAt channelText
            , channelExists current channel ->
                pure (204, Aeson.Null)
        ("POST", ["channels", channelText, "messages"])
            | Just channel <- channelAt channelText
            , channelExists current channel -> case Maybe.fromMaybe "" content of
                "" | null uploads -> pure (discordError 400 50006 "Cannot send an empty message")
                text
                    | Text.length text > 2000 -> pure invalidFormBody
                    | otherwise -> do
                        let replyTo = body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" \object -> object .: "message_reference" >>= Aeson.withObject "reference" (.: "message_id"))
                        case replyTo of
                            Just replied | Maybe.isNothing (findMessage current channel replied) -> pure invalidFormBody
                            _ -> do
                                message <- STM.atomically do
                                    created <- newMessage fake.state now botUser channel text (maybe Unreferring (`Replying` True) (replyTo >>= findMessage current channel))
                                    message <- attachFiles fake created uploads
                                    message <$ storeMessage fake.state message
                                dispatchMessageCreate fake message
                                pure (200, Aeson.toJSON message)
        ("POST", _)
            | Just channel <- webhookChannel path -> case (Maybe.fromMaybe "" content, body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" (.: "username"))) of
                ("", _) | null uploads -> pure (discordError 400 50006 "Cannot send an empty message")
                (text, Just username)
                    | Text.length text <= 2000
                    , not (Text.null username)
                    , Text.length username <= 80
                    , not ("discord" `Text.isInfixOf` Text.toLower username) ->
                        webhookPost now channel (body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" (.: "thread_name"))) User{id = UserID 350, username, globalName = Nothing, bot = Just True} text
                _ -> pure invalidFormBody
        ("GET", ["channels", channelText, "messages"])
            | Just channel <- channelAt channelText
            , channelExists current channel -> do
                let limit = maybe (Just (50 :: Int)) number (lookup "limit" query)
                    after = lookup "after" query >>= messageAt
                case limit of
                    Just wanted
                        | wanted >= 1 && wanted <= 100 ->
                            pure
                                ( 200
                                , Aeson.toJSON
                                    . reverse
                                    . take (fromIntegral wanted)
                                    . filter (\message -> maybe True (message.id >) after)
                                    . maybe [] Foldable.toList
                                    $ Map.lookup channel current.messages
                                )
                    _ -> pure invalidFormBody
        (_, ["channels", channelText, "messages", messageText])
            | Just channel <- channelAt channelText
            , Just messageID <- messageAt messageText ->
                case findMessage current channel messageID of
                    Nothing -> pure (discordError 404 10008 "Unknown Message")
                    Just message -> case method of
                        "GET" -> pure (200, Aeson.toJSON message)
                        "DELETE" -> do
                            STM.atomically (STM.modifyTVar' fake.state \state -> state{messages = Map.adjust (Sequence.filter (\kept -> kept.id /= messageID)) channel state.messages})
                            dispatch fake "MESSAGE_DELETE" (Aeson.toJSON MessageDeletion{id = messageID, channelID = channel, guildID = message.guildID})
                            pure (204, Aeson.Null)
                        "PATCH"
                            | message.author.id /= botUser.id -> pure (discordError 403 50005 "Cannot edit a message authored by another user")
                            | Just text <- content
                            , Text.length text <= 2000 -> do
                                let edited = message{content = text, editedTimestamp = Just now}
                                STM.atomically (STM.modifyTVar' fake.state \state -> state{messages = Map.adjust (fmap (\kept -> if kept.id == messageID then edited else kept)) channel state.messages})
                                dispatch fake "MESSAGE_UPDATE" (Aeson.toJSON edited)
                                pure (200, Aeson.toJSON edited)
                            | otherwise -> pure invalidFormBody
                        _ -> pure (discordError 405 0 "405: Method Not Allowed")
        ("PUT", ["channels", channelText, "messages", messageText, "reactions", _, "@me"])
            | Just channel <- channelAt channelText
            , Just messageID <- messageAt messageText ->
                pure (if Maybe.isJust (findMessage current channel messageID) then (204, Aeson.Null) else discordError 404 10008 "Unknown Message")
        ("POST", ["channels", channelText, "messages", messageText, "threads"])
            | Just channel <- channelAt channelText
            , Just messageID <- messageAt messageText
            , Just name <- nameField ->
                if Maybe.isJust (findMessage current channel messageID) then newThread name else pure (discordError 404 10008 "Unknown Message")
        ("POST", ["channels", channelText, "threads"])
            | Just channel <- channelAt channelText
            , Just name <- nameField
            , Just _ <- guildOf current channel ->
                newThread name
        ("GET", ["guilds", guildText])
            | guildAt guildText == Just guild -> pure (200, Aeson.toJSON guildObject)
        ("GET", ["guilds", guildText, "channels"])
            | guildAt guildText == Just guild -> pure (200, Aeson.toJSON guildChannelObjects)
        ("GET", ["guilds", guildText, "threads", "active"])
            | guildAt guildText == Just guild ->
                pure (200, Aeson.object ["threads" .= (activeThreads <> Map.elems current.threadChannels), "members" .= ([] :: [Aeson.Value])])
        ("GET", ["guilds", guildText, "members"])
            | guildAt guildText == Just guild ->
                let after = maybe (Just 0) number (lookup "after" query)
                    limit = maybe (Just (1 :: Int)) number (lookup "limit" query)
                 in pure case (after, limit) of
                        (Just afterID, Just wanted)
                            | wanted >= 1 && wanted <= 1000 ->
                                (200, Aeson.toJSON (take (fromIntegral wanted) [member | member@Member{user = Just User{id = UserID memberID}} <- members, memberID > afterID]))
                        _ -> invalidFormBody
        ("GET", ["guilds", guildText, "members", userText])
            | guildAt guildText == Just guild ->
                pure case List.find (\member -> fmap (.id) member.user == (UserID <$> number userText)) members of
                    Just member -> (200, Aeson.toJSON member)
                    Nothing -> discordError 404 10007 "Unknown Member"
        ("GET", ["channels", channelText])
            | Just channelID <- channelAt channelText ->
                pure case List.find (\known -> known.id == channelID) (guildChannelObjects <> activeThreads <> Map.elems current.threadChannels) of
                    Just found -> (200, Aeson.toJSON found)
                    Nothing
                        | channelID `elem` Map.elems current.dmChannels -> (200, Aeson.toJSON (dmChannel current channelID))
                        | otherwise -> discordError 404 10003 "Unknown Channel"
        ("PATCH", ["channels", channelText])
            | Just thread <- channelAt channelText
            , Map.member thread current.threadChannels
            , Just archiving <- body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" (.: "archived")) -> do
                STM.atomically (STM.modifyTVar' fake.state \state -> state{archived = (if archiving then Set.insert else Set.delete) thread state.archived})
                pure (200, Aeson.toJSON (Map.lookup thread current.threadChannels))
        ("GET", ["users", "@me"]) -> pure (200, Aeson.toJSON botUser)
        ("GET", ["users", "@me", "guilds"]) -> pure (200, Aeson.toJSON [GuildGone{id = guild, unavailable = Nothing}])
        ("GET", ["users", userText]) ->
            pure case List.find (\known -> Just known.id == (UserID <$> number userText)) [botUser, alice, bob] of
                Just user -> (200, Aeson.toJSON user)
                Nothing -> discordError 404 10013 "Unknown User"
        ("POST", ["users", "@me", "channels"])
            | Just recipient <- body >>= Aeson.Types.parseMaybe (Aeson.withObject "body" (.: "recipient_id")) -> do
                channel <- STM.atomically (dmChannelIn fake.state recipient)
                pure (200, Aeson.toJSON (dmChannel current channel))
        _ -> pure (discordError 404 0 "404: Not Found")
  where
    number text = case Text.Read.decimal text of
        Right (value, "") -> Just value
        _ -> Nothing
    guildAt text = GuildID <$> number text
    webhookPost :: Time.UTCTime -> ChannelID -> Maybe Text.Text -> User -> Text.Text -> IO (Int, Aeson.Value)
    webhookPost now channel threadName author text = do
        existing <- (.threadChannels) <$> STM.readTVarIO fake.state
        case (channel == tasks, ChannelID <$> (lookup "thread_id" query >>= number), threadName) of
            (False, Nothing, Nothing) -> posted channel
            (True, Just thread, Nothing) | (Map.lookup thread existing >>= (.parentID)) == Just channel -> posted thread
            (True, Nothing, Just name)
                | not (Text.null name)
                , Text.length name <= 100 -> do
                    message <- STM.atomically (created channel)
                    -- A forum's thread has the id of the message that starts it.
                    let MessageID word = message.id
                        thread = guildChannel (ChannelID word) 11 name (Just channel) Nothing []
                    STM.atomically (STM.modifyTVar' fake.state \state -> state{threadChannels = Map.insert thread.id thread state.threadChannels})
                    dispatch fake "THREAD_CREATE" (Aeson.toJSON thread)
                    store message{webhookID = message.webhookID, channelID = thread.id}
            (True, Nothing, Nothing) -> pure (discordError 400 220001 "Webhooks posted to forum channels must have a thread_name or thread_id")
            _ -> pure invalidFormBody
      where
        created place = (\message -> message{webhookID = Just (Snowflake 350)}) <$> newMessage fake.state now author place text Unreferring
        posted place = STM.atomically (created place) >>= store
        store blank = do
            message <- STM.atomically (attachFiles fake blank uploads >>= \message -> message <$ storeMessage fake.state message)
            dispatchMessageCreate fake message
            pure (if lookup "wait" query == Just "true" then (200, Aeson.toJSON message) else (204, Aeson.Null))
    newThread name = do
        thread <- STM.atomically do
            threadID <- ChannelID <$> newID fake.state
            let thread = guildChannel threadID 11 name Nothing Nothing []
            thread <$ STM.modifyTVar' fake.state \state -> state{threadChannels = Map.insert threadID thread state.threadChannels}
        dispatch fake "THREAD_CREATE" (Aeson.toJSON thread)
        pure (201, Aeson.toJSON thread)

dmChannel :: FakeState -> ChannelID -> Channel
dmChannel current channelID = Channel{id = channelID, type_ = ChannelType 1, name = Nothing, guildID = Nothing, parentID = Nothing, topic = Nothing, permissionOverwrites = Nothing, lastMessageID = Nothing, recipients = Just [user | (userID, direct) <- Map.toList current.dmChannels, direct == channelID, user <- [alice, bob], user.id == userID]}

inGuildCreate :: FakeState -> Channel -> Channel
inGuildCreate current Channel{id = channelID, type_, name, parentID, topic, permissionOverwrites} =
    Channel{id = channelID, type_, name, guildID = Nothing, parentID, topic, permissionOverwrites, lastMessageID = Map.lookup channelID current.messages >>= fmap (.id) . Sequence.lookup 0 . Sequence.reverse, recipients = Nothing}

showText :: (Show shown) => shown -> Text.Text
showText = Text.pack . show

-- | Looks for up to 20 seconds.
waitUntil :: String -> IO Bool -> IO ()
waitUntil what check = go (400 :: Int)
  where
    go remaining =
        check >>= \case
            True -> pure ()
            False
                | remaining == 0 -> assertFailure ("timed out waiting for " <> what)
                | otherwise -> Concurrent.threadDelay 50000 >> go (remaining - 1)
