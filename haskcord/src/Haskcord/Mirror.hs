-- | An account's channels as a branch of a ledger.
module Haskcord.Mirror (mirror, mirrorPaced) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception (bracket_)
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bits qualified as Bits
import Data.Foldable (for_, toList, traverse_)
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, getZonedTime, utcToLocalZonedTime, zonedTimeToUTC)
import Data.Void qualified as Void
import Haskcord.Event hiding (Attachment (..), Channel (..))
import Haskcord.Event qualified as Event
import Haskcord.Internal.Destination (ChannelKind (ForumChannel))
import Haskcord.Internal.Directory (channelKind)
import Haskcord.Internal.Gateway
import Haskcord.Internal.Object
import Haskcord.Internal.Picture (fetchFile)
import Haskcord.Internal.Rest hiding (account)
import Haskcord.Internal.Scene
import Kushim (Entry (..), Ledger, Mark (..))
import Kushim qualified
import Text.Read (readMaybe)

-- | Appends all that happens in the bot's servers and direct messages to the branch, for as long as Discord lets the bot in, and gives why it no longer does.
--
-- A connection that drops loses nothing: Discord sends again what came meanwhile. A mirror that was stopped fetches the messages that were sent without it, from the first time that it ran on, each once; the edits, deletions and reactions of that time are lost, and so are the messages of threads that were archived in it and those of who never wrote to the bot before.
--
-- The mark @…/caught-up@ is at the last event before which the branch has every message. It stays behind while a server's messages are still to be fetched, so that a mirror that is stopped then starts there again.
mirror :: Account -> Ledger -> Mark -> IO Failure
mirror = mirrorPaced 1_000_000

-- | 'mirror', where a second of the waits before Discord is tried again lasts so many microseconds.
mirrorPaced :: Int -> Account -> Ledger -> Mark -> IO Failure
mirrorPaced second account ledger branch = do
    (progress, scene) <- begun ledger branch
    here <- Mirror second account ledger branch <$> IORef.newIORef scene <*> IORef.newIORef progress <*> Concurrent.newQSem 8
    resumption <- STM.newTVarIO Nothing
    dispatches <- STM.newTQueueIO
    -- The gateway's heartbeats are read where its dispatches are, so handling one mustn't keep it waiting.
    let handling = Monad.forever do
            dispatch <- STM.atomically (STM.readTQueue dispatches)
            handle here dispatch
            for_ dispatch.position (STM.atomically . recordHandled resumption)
    either Void.absurd id <$> Async.race handling (runGateway second account resumption (STM.atomically . STM.writeTQueue dispatches))

data Mirror = Mirror
    { second :: Int
    , account :: Account
    , ledger :: Ledger
    , branch :: Mark
    , scene :: IORef.IORef Scene
    , progress :: IORef.IORef Progress
    , fetching :: Concurrent.QSem
    }

data Progress = Progress
    { after :: MessageID
    -- ^ The branch has every message up to this one.
    , seen :: Set MessageID
    -- ^ Those that it has after that.
    , awaited :: Maybe (Set GuildID)
    -- ^ The servers whose messages are still to be fetched. At first it isn't known which.
    , newest :: UTCTime
    -- ^ When the newest message or edit was.
    , edits :: Map MessageID UTCTime
    -- ^ The last edits, by the message.
    }

caughtUp :: Mark -> Mark
caughtUp (Mark name) = Mark (name <> "/caught-up")

begun :: Ledger -> Mark -> IO (Progress, Scene)
begun ledger branch = do
    now <- getZonedTime
    Kushim.transact ledger (Kushim.lookup (caughtUp branch)) >>= \case
        Nothing -> Kushim.transact ledger do
            ref <- Kushim.extend branch Kushim.Event{kind = ".discord-began", header = Map.fromList (timed now), body = ""}
            Kushim.mark (caughtUp branch) ref
        Just _ -> pure ()
    (start, before, since, met) <- Kushim.transact ledger do
        mark <- Kushim.lookup (caughtUp branch)
        end <- Kushim.lookup branch
        traverse_ Kushim.at end
        start <- Kushim.query (Kushim.oldest 1 (Kushim.ofKind ".discord-began"))
        before <- Kushim.query (Kushim.newest 500 (foldMap Kushim.upTo mark))
        since <- Kushim.query (foldMap Kushim.since mark)
        met <- Kushim.query (Kushim.ofKind ".discord-met")
        pure (start, before, since, met)
    let began = fromMaybe now (listToMaybe start >>= timeOf . (.event.header))
        messagesOf entries = Set.fromList [event.message | (_, event@Event{what = Said{}}) <- happened entries]
        after = maximum (MessageID (snowflakeAt (zonedTimeToUTC began)) : map settledBefore (Set.toList (messagesOf before)))
    pure
        ( Progress{after, seen = Set.filter (> after) (messagesOf before <> messagesOf since), awaited = Nothing, newest = zonedTimeToUTC now, edits = Map.empty}
        , emptyScene{places = Map.fromList [(place, directChannel place) | Entry{event} <- met, Just place <- [ChannelID <$> readMaybe (Text.unpack event.text)]]}
        )
  where
    -- Whom it is with is asked of Discord.
    directChannel place = Channel{id = place, type_ = ChannelType 1, name = Nothing, guildID = Nothing, parentID = Nothing, topic = Nothing, permissionOverwrites = Nothing, lastMessageID = Nothing, recipients = Nothing}

-- | Discord's messages can come out of the order of their ids, by less than a minute.
settledBefore :: MessageID -> MessageID
settledBefore (MessageID newest) = MessageID (newest - min newest (60_000 `Bits.shiftL` 22))

handle :: Mirror -> Dispatch -> IO ()
handle here Dispatch{name, payload} = case name of
    "READY" -> parsed \Ready{user, guilds} -> do
        learn here \scene -> scene{self = Just user, ownRoles = Map.empty}
        changing here \progress -> progress{awaited = Just (Set.fromList (map (.id) guilds))}
        direct <- Map.keys . Map.filter (isNothing . (.guildID)) . (.places) <$> IORef.readIORef here.scene
        traverse_ (catchUp here Nothing) direct
        settle here
    "GUILD_CREATE" -> parsed \GuildCreate{guild = Guild{id = guild, name = guildName, roles}, channels, threads} -> do
        learn here \scene ->
            scene
                { serverNames = Map.insert guild guildName scene.serverNames
                , places = Map.fromList [(channel.id, inGuild guild channel) | channel <- channels <> threads] <> scene.places
                , roleNames = Map.fromList [(role.id, role.name) | role <- roles] <> scene.roleNames
                }
        Progress{after} <- IORef.readIORef here.progress
        traverse_ (catchUp here (Just guild)) [channel.id | channel <- channels <> threads, channelKind channel.type_ `notElem` [Nothing, Just ForumChannel], maybe False (> after) channel.lastMessageID]
        changing here \progress -> progress{awaited = Set.delete guild <$> progress.awaited}
        settle here
    "GUILD_DELETE" -> parsed \GuildGone{id = guild, unavailable} -> do
        changing here \progress -> progress{awaited = (if unavailable == Just True then Set.insert else Set.delete) guild <$> progress.awaited}
        settle here
    "GUILD_MEMBER_UPDATE" -> parsed \MemberUpdate{guildID = guild, user, roles} ->
        learn here \scene -> if isOwn scene user.id then scene{ownRoles = Map.insert guild roles scene.ownRoles} else scene
    "MESSAGE_CREATE" -> parsed \message -> created here message.guildID [message]
    "MESSAGE_UPDATE" -> parsed (updated here)
    "MESSAGE_DELETE" -> parsed \MessageDeletion{id = message, channelID, guildID} -> do
        channel <- channelIn here guildID channelID
        at <- getZonedTime
        before <- saidIn here message
        record here [Event{channel, message, by = Nothing, at, what = Deleted, before}]
    "TYPING_START" -> parsed \TypingStart{channelID, userID} -> do
        scene <- IORef.readIORef here.scene
        Monad.unless (isOwn scene userID) do
            at <- getZonedTime
            Monad.void (Kushim.transact here.ledger (Kushim.extend here.branch (typed Typing{channel = channelID, by = userID, at})))
    "MESSAGE_REACTION_ADD" -> parsed (reacted here Reacted)
    "MESSAGE_REACTION_REMOVE" -> parsed (reacted here Unreacted)
    _
        | name `elem` ["CHANNEL_CREATE", "CHANNEL_UPDATE", "THREAD_CREATE", "THREAD_UPDATE"] ->
            parsed \channel -> learn here \scene -> scene{places = Map.insert channel.id channel scene.places}
        | otherwise -> pure ()
  where
    parsed :: (Aeson.FromJSON event) => (event -> IO ()) -> IO ()
    parsed action = for_ (Aeson.Types.parseMaybe Aeson.parseJSON payload) action

-- | What the message said last, if the mirror has it.
saidIn :: Mirror -> MessageID -> IO (Maybe Text)
saidIn here message = do
    events <- Kushim.transact here.ledger (Kushim.lookup here.branch >>= foldMap (\end -> Kushim.at end >> Kushim.query (Kushim.field ".message" (snowflakeText message) <> Kushim.ofKind "discord")))
    pure (listToMaybe [inWords text | (_, event) <- reverse (happened events), Just text <- [textIn event.what]])
  where
    textIn = \case
        Said{text} -> Just text
        Edited{text} -> Just text
        _ -> Nothing

inGuild :: GuildID -> Channel -> Channel
inGuild guild Channel{id = channel, type_, name, parentID, topic, permissionOverwrites, lastMessageID, recipients} = Channel{id = channel, type_, name, guildID = Just guild, parentID, topic, permissionOverwrites, lastMessageID, recipients}

learn :: Mirror -> (Scene -> Scene) -> IO ()
learn here change = IORef.atomicModifyIORef' here.scene ((,()) . change)

changing :: Mirror -> (Progress -> Progress) -> IO ()
changing here = IORef.modifyIORef' here.progress

-- | Asks until Discord answers or refuses. An answer that can't be read is none, since the next would be the same.
ask :: (Aeson.FromJSON answer) => Mirror -> DiscordRequest -> IO (Maybe answer)
ask here request = go 1
  where
    go wait =
        requestDecoded here.account request >>= \case
            Left failure | isPassing failure, not (isUnreadable failure) -> Concurrent.threadDelay (wait * here.second) >> go (min 60 (2 * wait))
            answer -> pure (either (const Nothing) Just answer)
    isUnreadable = \case
        UnexpectedResponse _ -> True
        _ -> False

-- | Appends the messages that were sent in the channel after the last that is settled, a page at a time.
catchUp :: Mirror -> Maybe GuildID -> ChannelID -> IO ()
catchUp here server channel = IORef.readIORef here.progress >>= pagesFrom . (.after)
  where
    pagesFrom after =
        ask here (get ["channels", snowflakeText channel, "messages"]){query = [("limit", "100"), ("after", snowflakeText after)]} >>= traverse_ \page -> do
            -- one that can't be read doesn't keep back the others
            let messages = List.sortOn (.id) (mapMaybe (Aeson.Types.parseMaybe Aeson.parseJSON) page) :: [MessageObject]
            created here server messages
            Monad.when (length page == 100) (traverse_ (pagesFrom . (.id)) (listToMaybe (reverse messages)))

-- | Appends those of the messages, which are of one channel, that the branch doesn't have.
created :: Mirror -> Maybe GuildID -> [MessageObject] -> IO ()
created here server messages = do
    Progress{seen} <- IORef.readIORef here.progress
    let new = filter ((`Set.notMember` seen) . (.id)) messages
    for_ new (acquaint here server)
    events <- Async.forConcurrently new \message -> do
        attachments <- traverse (kept here) (attachmentsOf message)
        scene <- IORef.readIORef here.scene
        pingsRole <- mentionsOwnRole here server message
        channel <- channelIn here server message.channelID
        at <- utcToLocalZonedTime message.timestamp
        let (author, what) = said scene pingsRole server attachments message
        pure Event{channel, message = message.id, by = Just author, at, what, before = Nothing}
    changing here \progress -> progress{seen = progress.seen <> Set.fromList (map (.id) new), newest = maximum (progress.newest : map (.timestamp) new)}
    record here events

-- | Keeps the attachment in the ledger, and gives the line that the message has for it.
kept :: Mirror -> Attachment -> IO (Event.Attachment, Text)
kept here attachment = do
    found <- bracket_ (Concurrent.waitQSem here.fetching) (Concurrent.signalQSem here.fetching) (fetchFile attachment)
    stored <- traverse (Kushim.transact here.ledger . Kushim.append Nothing . uncurry blob) found
    pure (Event.Attachment{id = attachment.id, name = attachment.filename}, maybe named (showing attachment.filename) stored)
  where
    named = "[file " <> attachment.filename <> ", " <> Text.pack (show ((attachment.size + 999) `div` 1000)) <> " kB]"

-- | Learns what the message's names take that the mirror hasn't heard of.
acquaint :: Mirror -> Maybe GuildID -> MessageObject -> IO ()
acquaint here server message = do
    scene <- IORef.readIORef here.scene
    let users = concat [source.author : source.mentions | source <- message : toList message.referencedMessage, isNothing source.webhookID]
    learn here \known -> known{people = Map.fromList [(user.id, user) | user <- users] <> known.people}
    for_ server \guild -> for_ message.member (learn here . nicknamed guild message.author.id . (.nick))
    called here server users
    for_ server \guild -> Monad.when (Map.notMember guild scene.serverNames || any (`Map.notMember` scene.roleNames) message.mentionRoles) do
        found <- ask here (get ["guilds", snowflakeText guild])
        for_ found \Guild{name, roles} -> learn here \known -> known{serverNames = Map.insert guild name known.serverNames, roleNames = Map.fromList [(role.id, role.name) | role <- roles] <> known.roleNames}
    Monad.void (channelIn here server message.channelID)
    for_ (mentionedChannels message.content) (known' here)

nicknamed :: GuildID -> UserID -> Maybe Text -> Scene -> Scene
nicknamed guild user nickname scene = scene{nicknames = Map.insert (guild, user) nickname scene.nicknames}

-- | Learns the nicknames that the users have in the server, asked of Discord if they aren't known. Who isn't in the server has none.
called :: Mirror -> Maybe GuildID -> [User] -> IO ()
called here server users = for_ server \guild -> for_ users \user -> do
    scene <- IORef.readIORef here.scene
    Monad.when (Map.notMember (guild, user.id) scene.nicknames) do
        found <- ask here (get ["guilds", snowflakeText guild, "members", snowflakeText user.id])
        learn here (nicknamed guild user.id (found >>= \member -> (member :: Member).nick))

-- | What is known of the channel, asked of Discord if it has no name yet.
known' :: Mirror -> ChannelID -> IO ()
known' here channel = do
    scene <- IORef.readIORef here.scene
    Monad.unless (maybe False (\found -> isJust found.name || isJust found.recipients) (Map.lookup channel scene.places)) do
        found <- ask here (get ["channels", snowflakeText channel])
        for_ found \new -> learn here \known -> known{places = Map.insert channel new known.places}

channelIn :: Mirror -> Maybe GuildID -> ChannelID -> IO Event.Channel
channelIn here server channel = do
    before <- IORef.readIORef here.scene
    known' here channel
    scene <- IORef.readIORef here.scene
    for_ (Map.lookup channel scene.places >>= (.parentID)) (known' here)
    place <- (\known -> channelOf known server channel) <$> IORef.readIORef here.scene
    Monad.when (isNothing server && Map.notMember channel before.places) (Monad.void (Kushim.transact here.ledger (Kushim.extend here.branch Kushim.Event{kind = ".discord-met", header = mempty, body = Kushim.Text (snowflakeText place.id)})))
    pure place

mentionsOwnRole :: Mirror -> Maybe GuildID -> MessageObject -> IO Bool
mentionsOwnRole here server message = case (server, message.mentionRoles) of
    (Just guild, mentioned@(_ : _)) -> do
        scene <- IORef.readIORef here.scene
        roles <- case (Map.lookup guild scene.ownRoles, scene.self) of
            (Just roles, _) -> pure roles
            (Nothing, Nothing) -> pure []
            (Nothing, Just self) -> do
                roles <- maybe [] (\Member{roles} -> roles) <$> ask here (get ["guilds", snowflakeText guild, "members", snowflakeText self.id])
                roles <$ learn here \known -> known{ownRoles = Map.insert guild roles known.ownRoles}
        pure (any (`elem` roles) mentioned)
    _ -> pure False

-- | An update is an edit only if its edit is new: Discord sends one too when it shows what a link leads to, days later even.
updated :: Mirror -> MessageObject -> IO ()
updated here message = for_ message.editedTimestamp \editedAt -> do
    Progress{newest, edits} <- IORef.readIORef here.progress
    let recent = Map.filter (> oldestEdit) edits
        oldestEdit = addUTCTime -60 newest
    Monad.when (editedAt > oldestEdit && maybe True (< editedAt) (Map.lookup message.id recent)) do
        changing here \progress -> progress{newest = max newest editedAt, edits = Map.insert message.id editedAt recent}
        acquaint here message.guildID message
        channel <- channelIn here message.guildID message.channelID
        scene <- IORef.readIORef here.scene
        at <- utcToLocalZonedTime editedAt
        before <- saidIn here message.id
        record here [Event{channel, message = message.id, by = Just (fst (said scene False message.guildID [] message)), at, what = Edited{text = readableIn scene message.guildID message.mentions message.content}, before}]

reacted :: Mirror -> (Text -> Maybe Person -> Action) -> Reaction -> IO ()
reacted here what reaction = do
    channel <- channelIn here reaction.guildID reaction.channelID
    by <- maybe (person reaction.userID) (pure . Just) (reaction.member >>= (.user))
    scene <- IORef.readIORef here.scene
    -- Only an addition says whose the message is.
    author <- case reaction.messageAuthorID of
        Just author -> pure (if isOwn scene author then scene.self else Map.lookup author scene.people)
        Nothing -> fmap (\message -> (message :: MessageObject).author) <$> ask here (get ["channels", snowflakeText reaction.channelID, "messages", snowflakeText reaction.messageID])
    called here reaction.guildID (toList by <> toList author)
    named <- (`personOf` reaction.guildID) <$> IORef.readIORef here.scene
    at <- getZonedTime
    before <- saidIn here reaction.messageID
    record here [Event{channel, message = reaction.messageID, by = named <$> by, at, what = what (emojiName reaction.emoji) (named <$> author), before}]
  where
    person user =
        Map.lookup user . (.people) <$> IORef.readIORef here.scene >>= \case
            Just found -> pure (Just found)
            Nothing -> do
                found <- ask here (get ["users", snowflakeText user])
                found <$ for_ found \new -> learn here \known -> known{people = Map.insert user new known.people}

-- | Appends what happened. While nothing is awaited, the branch then has every message up to there.
record :: Mirror -> [Event] -> IO ()
record here events = Monad.unless (null events) do
    Progress{awaited} <- IORef.readIORef here.progress
    Kushim.transact here.ledger do
        refs <- traverse (Kushim.extend here.branch . recorded) events
        Monad.when (awaited == Just Set.empty) (for_ (listToMaybe (reverse refs)) (Kushim.mark (caughtUp here.branch)))
    settled here

-- | If nothing is awaited any more, the branch has every message.
settle :: Mirror -> IO ()
settle here = do
    Progress{awaited} <- IORef.readIORef here.progress
    Monad.when (awaited == Just Set.empty) (Kushim.transact here.ledger (Kushim.lookup here.branch >>= traverse_ (Kushim.mark (caughtUp here.branch))))
    settled here

settled :: Mirror -> IO ()
settled here = changing here \progress ->
    if progress.awaited == Just Set.empty
        then
            let after = maximum (progress.after : map settledBefore (toList (Set.lookupMax progress.seen)))
             in progress{after, seen = snd (Set.split after progress.seen)}
        else progress
