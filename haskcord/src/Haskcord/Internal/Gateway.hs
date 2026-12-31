-- | Discord's gateway (<https://discord.com/developers/docs/events/gateway>): a websocket on which the bot identifies, keeps a heartbeat, and receives dispatches, each an event of Discord's. A connection that drops, or that Discord asks to be made again, is resumed, so that Discord replays what was missed meanwhile; one Discord won't resume is identified anew. A gateway run again resumes where the last left off, after the last dispatch its handler's owner recorded as handled ('recordHandled').
module Haskcord.Internal.Gateway (
    Dispatch (..),
    Position (..),
    Resumption,
    runGateway,
    isPassing,
    recordHandled,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Except qualified as Except
import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bits ((.|.))
import Data.Bits qualified as Bits
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef qualified as IORef
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time qualified as Time
import Data.Void qualified as Void
import Data.Word qualified as Word
import Haskcord.Internal.Object
import Haskcord.Internal.Rest
import Network.URI qualified as URI
import Network.WebSockets qualified as WebSockets
import System.Random qualified as Random
import Wuss qualified

-- | An event of Discord's, by its name, such as @MESSAGE_CREATE@, with its payload and its place in its session.
data Dispatch = Dispatch {name :: Text.Text, payload :: Aeson.Value, position :: Maybe Position}
    deriving (Eq, Show)

-- | A dispatch's session and sequence number, after which a resume replays what came.
data Position = Position {sessionID :: Text.Text, sequenceNumber :: Int}
    deriving (Eq, Show)

-- | Guilds, guild messages, their reactions and typing, the same of direct messages, and messages' content, which Discord asks bots in more than 100 guilds to be approved for.
gatewayIntents :: Int
gatewayIntents = foldr ((.|.) . Bits.bit) 0 [0 :: Int, 9, 10, 11, 12, 13, 14, 15]

-- | What resumes a gateway connection.
data Session = Session {sessionID :: Text.Text, resumeURL :: Text.Text}
    deriving (Eq, Show)

-- | Discord replays the session's dispatches after this sequence number.
data Resumption = Resumption {session :: Session, handled :: Maybe Int}
    deriving (Eq, Show)

-- | Records the dispatch at the position as handled, unless its session is no longer the one to resume.
recordHandled :: STM.TVar (Maybe Resumption) -> Position -> STM.STM ()
recordHandled resumption Position{sessionID, sequenceNumber} =
    STM.modifyTVar' resumption \case
        Just current | current.session.sessionID == sessionID -> Just current{handled = Just sequenceNumber}
        other -> other

data Next = Resume | Identify | Rejected Failure

newtype HandlerThrew = HandlerThrew Exception.SomeException
    deriving (Show)

instance Exception.Exception HandlerThrew

-- | Connects to the gateway as the bot, or resumes the session the resumption names, and hands each dispatch to the handler, in Discord's order, until Discord rejects the bot. The resumption holds each session from its @READY@ on, and is emptied when Discord won't resume it. Within a run, a connection resumes after the last dispatch the handler was given. A connection that ends is made again at once if it lasted 'healthyConnection' since the bot was on it, and otherwise after a wait that doubles up to a minute, which such a connection resets; so is one on which the gateway hasn't begun within ten seconds. What the handler throws ends it, and is thrown on.
--
-- Before it identifies it waits the longer, the fewer times Discord still lets it that day ('identifyingPause'), so that a program that is started over and over doesn't lose the bot its token.
--
-- The number is how many microseconds a second of the waits before it connects again lasts.
runGateway :: Int -> Account -> STM.TVar (Maybe Resumption) -> (Dispatch -> IO ()) -> IO Failure
runGateway second config resumption handler = do
    sequenceNumber <- IORef.newIORef . (>>= (.handled)) =<< STM.readTVarIO resumption
    let connectAgain wait =
            opening >>= \case
                Left failure
                    | isPassing failure -> Concurrent.threadDelay wait >> connectAgain (min maximumWait (2 * wait))
                    | otherwise -> pure failure
                Right (token, resuming, target) -> do
                    connected <- STM.newTVarIO Nothing
                    begun <- MVar.newEmptyMVar
                    ended <- Exception.try @Exception.SomeException (withinHandshake (10 * second) begun (connect target (converse token resuming connected (MVar.putMVar begun ()))))
                    healthy <-
                        STM.readTVarIO connected >>= \case
                            Nothing -> pure False
                            Just since -> (>= healthyConnection) . (`Time.diffUTCTime` since) <$> Time.getCurrentTime
                    let pause = if healthy then 0 else wait
                        nextWait = if healthy then initialWait else min maximumWait (2 * wait)
                    case ended of
                        Right (Rejected rejection) -> pure rejection
                        Right Resume -> Concurrent.threadDelay pause >> connectAgain nextWait
                        Right Identify -> do
                            STM.atomically (STM.writeTVar resumption Nothing)
                            IORef.writeIORef sequenceNumber Nothing
                            Random.randomRIO (second, 5 * second) >>= Concurrent.threadDelay . max pause
                            connectAgain nextWait
                        Left exception
                            | Just (HandlerThrew thrown) <- Exception.fromException exception -> Exception.throwIO thrown
                            | Just (_ :: Exception.SomeAsyncException) <- Exception.fromException exception -> Exception.throwIO exception
                            | otherwise -> Concurrent.threadDelay pause >> connectAgain nextWait
        opening = Except.runExceptT do
            token <- Except.ExceptT (readBotToken config)
            Trans.lift (STM.readTVarIO resumption) >>= \case
                Just Resumption{session} -> pure (token, Just session, session.resumeURL)
                Nothing -> do
                    GatewayBot{url, sessionStartLimit} <- Except.ExceptT (requestDecoded config (get ["gateway", "bot"]))
                    Trans.lift (threadPause (identifyingPause sessionStartLimit))
                    pure (token, Nothing, url)
        converse token resuming connected begin connection = do
            interval <- receiveHello connection
            begin
            case resuming of
                Just Session{sessionID} -> do
                    lastSequence <- IORef.readIORef sequenceNumber
                    sendPayload connection 6 (Aeson.object ["token" .= authorization token, "session_id" .= sessionID, "seq" .= lastSequence])
                Nothing ->
                    sendPayload
                        connection
                        2
                        ( Aeson.object
                            [ "token" .= authorization token
                            , "intents" .= gatewayIntents
                            , "properties" .= Aeson.object ["os" .= ("linux" :: Text.Text), "browser" .= ("haskcord" :: Text.Text), "device" .= ("haskcord" :: Text.Text)]
                            ]
                        )
            acknowledged <- STM.newTVarIO True
            either id id
                <$> Async.race
                    (heartbeat connection interval sequenceNumber acknowledged)
                    ( receive connection sequenceNumber acknowledged \name payload sequenceNumberOf -> do
                        Monad.when (name `elem` ["READY", "RESUMED"]) (Time.getCurrentTime >>= STM.atomically . STM.writeTVar connected . Just)
                        Monad.when (name == "READY") case Aeson.Types.parseMaybe Aeson.parseJSON payload of
                            Just Ready{sessionID, resumeGatewayURL} ->
                                STM.atomically (STM.writeTVar resumption (Just Resumption{session = Session{sessionID, resumeURL = resumeGatewayURL}, handled = Nothing}))
                            Nothing -> pure ()
                        session <- fmap (.session.sessionID) <$> STM.readTVarIO resumption
                        let dispatch = Dispatch{name, payload, position = Position <$> session <*> sequenceNumberOf}
                        Exception.try @Exception.SomeException (handler dispatch) >>= \case
                            Left thrown | Maybe.isNothing (Exception.fromException @Exception.SomeAsyncException thrown) -> Exception.throwIO (HandlerThrew thrown)
                            Left thrown -> Exception.throwIO thrown
                            Right () -> pure ()
                    )
    connectAgain initialWait
  where
    initialWait = second
    maximumWait = 60 * second

-- | In seconds: the time until the count begins anew, shared among the identifies that are left, times the square of the part of them that is used. It is nothing for the first, 43 for the 500th of 1000 in a day, and 700 for the 900th.
identifyingPause :: SessionStarts -> Double
identifyingPause SessionStarts{total, remaining, resetAfter} = fromIntegral resetAfter / 1000 / fromIntegral (max 1 remaining) * used * used
  where
    used = 1 - fromIntegral remaining / fromIntegral (max 1 total)

threadPause :: Double -> IO ()
threadPause seconds = Concurrent.threadDelay (ceiling (seconds * 1000000))

-- | Whether the same request may be answered later.
isPassing :: Failure -> Bool
isPassing = \case
    DiscordUnreachable _ -> True
    UnexpectedResponse _ -> True
    DiscordRefused{status} -> status == 429 || status >= 500
    _ -> False

healthyConnection :: Time.NominalDiffTime
healthyConnection = 60

data HandshakeTimedOut = HandshakeTimedOut
    deriving (Show)

instance Exception.Exception HandshakeTimedOut

withinHandshake :: Int -> MVar.MVar () -> IO a -> IO a
withinHandshake limit begun connection = either Void.absurd id <$> Async.race watch connection
  where
    watch =
        Concurrent.threadDelay limit >> MVar.tryReadMVar begun >>= \case
            Nothing -> Exception.throwIO HandshakeTimedOut
            Just () -> Monad.forever (Concurrent.threadDelay maxBound)

connect :: Text.Text -> (WebSockets.Connection -> IO a) -> IO a
connect url app = case URI.parseURI (Text.unpack url) of
    Just uri
        | Just authority <- URI.uriAuthority uri ->
            let host = URI.uriRegName authority
                portOr :: Int -> Int
                portOr fallback = maybe fallback read (Monad.mfilter (not . null) (Just (drop 1 (URI.uriPort authority))))
                path = (if null (URI.uriPath uri) then "/" else URI.uriPath uri) <> "?v=10&encoding=json"
             in case URI.uriScheme uri of
                    "wss:" -> Wuss.runSecureClient host (fromIntegral (portOr 443)) path app
                    "ws:" -> WebSockets.runClient host (portOr 80) path app
                    scheme -> Exception.throwIO (userError ("not a websocket URL's scheme: " <> scheme))
    _ -> Exception.throwIO (userError ("not a gateway URL: " <> Text.unpack url))

data Payload = Payload {opcode :: Int, data_ :: Aeson.Value, sequenceNumber :: Maybe Int, name :: Maybe Text.Text}

instance Aeson.FromJSON Payload where
    parseJSON = Aeson.withObject "gateway payload" \object ->
        Payload <$> object .: "op" <*> (Maybe.fromMaybe Aeson.Null <$> object .:? "d") <*> object .:? "s" <*> object .:? "t"

sendPayload :: WebSockets.Connection -> Int -> Aeson.Value -> IO ()
sendPayload connection opcode payloadData = WebSockets.sendTextData connection (Aeson.encode (Aeson.object ["op" .= opcode, "d" .= payloadData]))

receivePayload :: WebSockets.Connection -> IO Payload
receivePayload connection =
    WebSockets.receiveData connection >>= \message -> case Aeson.eitherDecode message of
        Right payload -> pure payload
        Left why -> Exception.throwIO (userError ("the gateway sent what isn't a payload: " <> why))

receiveHello :: WebSockets.Connection -> IO Int
receiveHello connection =
    receivePayload connection >>= \payload -> case (payload.opcode, Aeson.Types.parseMaybe (Aeson.withObject "hello" (.: "heartbeat_interval")) payload.data_) of
        (10, Just milliseconds) -> pure (milliseconds * 1000)
        _ -> Exception.throwIO (userError "the gateway didn't begin with HELLO")

heartbeat :: WebSockets.Connection -> Int -> IORef.IORef (Maybe Int) -> STM.TVar Bool -> IO Next
heartbeat connection interval sequenceNumber acknowledged = do
    Random.randomRIO (0, interval) >>= Concurrent.threadDelay
    beat
  where
    beat =
        STM.readTVarIO acknowledged >>= \case
            False -> do
                WebSockets.sendCloseCode connection 4000 ("no heartbeat acknowledged" :: Text.Text)
                pure Resume
            True -> do
                STM.atomically (STM.writeTVar acknowledged False)
                sendBeat connection sequenceNumber
                Concurrent.threadDelay interval
                beat

sendBeat :: WebSockets.Connection -> IORef.IORef (Maybe Int) -> IO ()
sendBeat connection sequenceNumber = IORef.readIORef sequenceNumber >>= sendPayload connection 1 . Aeson.toJSON

receive :: WebSockets.Connection -> IORef.IORef (Maybe Int) -> STM.TVar Bool -> (Text.Text -> Aeson.Value -> Maybe Int -> IO ()) -> IO Next
receive connection sequenceNumber acknowledged handler = loop
  where
    loop =
        Exception.try (receivePayload connection) >>= \case
            Left (WebSockets.CloseRequest code reason) -> pure (afterClose code (Text.Encoding.decodeUtf8Lenient (ByteString.Lazy.toStrict reason)))
            Left other -> Exception.throwIO other
            Right payload -> case payload.opcode of
                0 -> do
                    Monad.forM_ payload.sequenceNumber (IORef.writeIORef sequenceNumber . Just)
                    Monad.forM_ payload.name \name -> handler name payload.data_ payload.sequenceNumber
                    loop
                1 -> sendBeat connection sequenceNumber >> loop
                7 -> pure Resume
                9 -> pure (if payload.data_ == Aeson.Bool True then Resume else Identify)
                11 -> STM.atomically (STM.writeTVar acknowledged True) >> loop
                _ -> loop

afterClose :: Word.Word16 -> Text.Text -> Next
afterClose code reason
    | code `elem` [4004, 4010, 4011, 4012, 4013, 4014] = Rejected GatewayRejected{closeCode = code, reason}
    | code `elem` [4007, 4009] = Identify
    | otherwise = Resume
