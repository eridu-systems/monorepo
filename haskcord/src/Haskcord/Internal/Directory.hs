-- | The channels of the account's servers that the bot can send to, their users, and the names in what it is to write. They are asked of Discord's API each time, so sending needs no running mirror. Listing a guild's members needs the privileged Server Members intent.
module Haskcord.Internal.Directory (
    servers,
    sendableChannels,
    channelKind,
    guildUsers,
    channelGuild,
    viewChannel,
    sendMessages,
    sendMessagesInThreads,
    markupIn,
) where

import Control.Monad qualified as Monad
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Except qualified as Except
import Data.Bits ((.&.), (.|.))
import Data.Bits qualified as Bits
import Data.Coerce qualified as Coerce
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Haskcord.Internal.Destination
import Haskcord.Internal.Object
import Haskcord.Internal.Rest
import Haskcord.Internal.Text

-- | <https://discord.com/developers/docs/topics/permissions#permissions-bitwise-permission-flags>
administrator, viewChannel, sendMessages, sendMessagesInThreads :: Permissions
administrator = Bits.bit 3
viewChannel = Bits.bit 10
sendMessages = Bits.bit 11
sendMessagesInThreads = Bits.bit 38

channelPermissions :: Guild -> UserID -> [RoleID] -> Channel -> Permissions
channelPermissions guild user roles channel
    | guild.ownerID == user || Bits.zeroBits /= base .&. administrator = Bits.complement Bits.zeroBits
    | otherwise = overwrite (overwritesOf [user]) (overwrite (overwritesOf roles) (overwrite (overwritesOf [everyone]) base))
  where
    everyone = RoleID (Coerce.coerce guild.id)
    base = List.foldl' (.|.) Bits.zeroBits [role.permissions | role <- guild.roles, role.id == everyone || role.id `elem` roles]
    overwritesOf :: forall target. (Coerce.Coercible target Snowflake) => [target] -> [Overwrite]
    overwritesOf targets = [found | found <- Maybe.fromMaybe [] channel.permissionOverwrites, found.id `elem` Coerce.coerce @[target] @[Snowflake] targets]
    overwrite overwrites permissions =
        let allowed = List.foldl' (.|.) Bits.zeroBits ((.allow) <$> overwrites)
            denied = List.foldl' (.|.) Bits.zeroBits ((.deny) <$> overwrites)
         in (permissions .&. Bits.complement denied) .|. allowed

-- | The servers that the bot is in: Discord says at most 200 at once, which is all it has here.
servers :: Account -> IO (Either Failure [GuildID])
servers config = fmap (map \(GuildGone{id = guild}) -> guild) <$> requestDecoded config (get ["users", "@me", "guilds"])

-- | The channels and threads of the guild that hold messages and that the bot can see and send to, in the guild's order, threads last. A thread's permissions are its channel's.
sendableChannels :: Account -> GuildID -> IO (Either Failure [ChannelEntry])
sendableChannels config guildID = Except.runExceptT do
    self <- Except.ExceptT (currentUser config)
    guild <- Except.ExceptT (guildObject config guildID)
    member :: Member <- Except.ExceptT (requestDecoded config (get ["guilds", snowflakeText guildID, "members", snowflakeText self.id]))
    channels <- Except.ExceptT (guildChannels config guildID)
    let byID = Map.fromList [(channel.id, channel) | channel <- channels]
        entry channel = do
            kind <- channelKind channel.type_
            name <- channel.name
            (permissionsOf, send) <- case kind of
                Thread -> (,sendMessagesInThreads) <$> (channel.parentID >>= (`Map.lookup` byID))
                _ -> Just (channel, sendMessages)
            let needed = viewChannel .|. send
            Monad.guard (channelPermissions guild self.id member.roles permissionsOf .&. needed == needed)
            Just ChannelEntry{id = channel.id, name, guild = guildID, guildName = guild.name, kind, topic = channel.topic}
    pure (Maybe.mapMaybe entry channels)

-- | Of the kinds that hold messages, or threads that do: text, announcement, voice, forum, and the three kinds of thread.
channelKind :: ChannelType -> Maybe ChannelKind
channelKind (ChannelType number)
    | number `elem` [0, 5] = Just TextChannel
    | number == 2 = Just VoiceChannel
    | number == 15 = Just ForumChannel
    | number `elem` [10, 11, 12] = Just Thread
    | otherwise = Nothing

guildObject :: Account -> GuildID -> IO (Either Failure Guild)
guildObject config guild = requestDecoded config (get ["guilds", snowflakeText guild])

currentUser :: Account -> IO (Either Failure User)
currentUser config = requestDecoded config (get ["users", "@me"])

guildChannels :: Account -> GuildID -> IO (Either Failure [Channel])
guildChannels config guild = Except.runExceptT do
    channels <- Except.ExceptT (requestDecoded config (get ["guilds", snowflakeText guild, "channels"]))
    ActiveThreads{threads} <- Except.ExceptT (requestDecoded config (get ["guilds", snowflakeText guild, "threads", "active"]))
    pure (channels <> threads)

-- | The guild that the channel is in, if it is in one.
channelGuild :: Account -> ChannelID -> IO (Either Failure (Maybe GuildID))
channelGuild config channel = fmap (\(found :: Channel) -> found.guildID) <$> requestDecoded config (get ["channels", snowflakeText channel])

-- | The members of the account's servers but the bot, each once, with their display names and nicknames. Users met only elsewhere, as in DMs, aren't among them: Discord's API can't list them.
guildUsers :: Account -> IO (Either Failure [UserEntry])
guildUsers config = Except.runExceptT do
    self <- Except.ExceptT (currentUser config)
    guilds <- Except.ExceptT (servers config)
    members <- concat <$> traverse (Except.ExceptT . guildMembers config) guilds
    let entries = List.foldl' (add self) Map.empty [(user, member.nick) | member <- members, Just user <- [member.user]]
    pure (snd <$> List.sortOn fst (Map.elems entries))
  where
    add self entries (user, nickname)
        | user.id == self.id = entries
        | otherwise =
            let (order, known) = Maybe.fromMaybe (Map.size entries, UserEntry{id = user.id, username = user.username, otherNames = []}) (Map.lookup user.id entries)
                named = List.foldl' (\names name -> if name `elem` names then names else names <> [name]) known.otherNames (Maybe.catMaybes [user.globalName, nickname])
             in Map.insert user.id (order, known{otherNames = named}) entries

membersPerPage :: Int
membersPerPage = 1000

guildMembers :: Account -> GuildID -> IO (Either Failure [Member])
guildMembers config guild = go Nothing []
  where
    go after earlier =
        requestDecoded config (get ["guilds", snowflakeText guild, "members"]){query = ("limit", Text.pack (show membersPerPage)) : [("after", snowflakeText user) | Just user <- [after]]} >>= \case
            Left failure -> pure (Left failure)
            Right page
                | length page < membersPerPage -> pure (Right (earlier <> page))
                | otherwise -> go (Just (maximum [user.id | Member{user = Just user} <- page])) (earlier <> page)

-- | The text as Discord's markup, its names looked up in the account's servers: users in all of them, roles in the one the text goes to, as 'channelGuild' or the like gives it, and channels and emoji in that one first, then the others. What a name needs is asked of Discord only once the text holds such a name, and only once.
markupIn :: Account -> IO (Either Failure (Maybe GuildID)) -> Text.Text -> IO (Either Failure Text.Text)
markupIn config destinationGuild text = do
    usersNamed <- once (fmap usersByName <$> guildUsers config)
    guildOf <- once destinationGuild
    guildOnce <- onceEach (guildObject config)
    channelsOf <- onceEach (guildChannels config)
    guilds <- once (servers config)
    let guildsFirst = (\first -> maybe id (\guild -> (guild :) . filter (/= guild)) first) <$> guildOf <*> guilds
        lookups =
            Markup
                { user = \name ->
                    usersNamed <&> \named -> case named name of
                        [one] -> Just one.id
                        _ -> Nothing
                , role = \name ->
                    guildOf >>= \case
                        Nothing -> pure Nothing
                        Just guild -> guildOnce guild <&> \found -> (.id) <$> List.find (\role -> role.id /= RoleID (Coerce.coerce guild) && sameName role.name name) found.roles
                , channel = \name ->
                    guildsFirst >>= firstFound \guild ->
                        channelsOf guild <&> \channels -> (.id) <$> List.find (\channel -> channel.type_ /= category && maybe False (sameName name) channel.name) channels
                , emoji = \name ->
                    guildsFirst >>= firstFound \guild ->
                        guildOnce guild <&> \found ->
                            Maybe.listToMaybe [CustomEmoji{id = emojiID, name, animated = animated == Just True} | Emoji{id = Just emojiID, name = Just named, animated} <- found.emojis, named == name]
                }
    Except.runExceptT (markup lookups text)
  where
    category = ChannelType 4
    firstFound find = \case
        [] -> pure Nothing
        guild : rest -> find guild >>= maybe (firstFound find rest) (pure . Just)

once :: IO (Either Failure a) -> IO (Except.ExceptT Failure IO a)
once action = ($ ()) <$> onceEach (const action)

onceEach :: (Ord key) => (key -> IO (Either Failure a)) -> IO (key -> Except.ExceptT Failure IO a)
onceEach action = do
    known <- IORef.newIORef Map.empty
    pure \key ->
        Trans.lift (Map.lookup key <$> IORef.readIORef known) >>= \case
            Just value -> pure value
            Nothing -> do
                value <- Except.ExceptT (action key)
                Trans.lift (IORef.modifyIORef' known (Map.insert key value))
                pure value
