-- | Discord's objects, as its API and gateway spell them in JSON, with the fields that Haskcord reads: <https://discord.com/developers/docs/resources/message> and its neighbours. Fields Discord may leave out are 'Maybe'.
module Haskcord.Internal.Object (
    Snowflake (..),
    GuildID (..),
    ChannelID (..),
    MessageID (..),
    UserID (..),
    RoleID (..),
    EmojiID (..),
    AttachmentID (..),
    Permissions (..),
    User (..),
    Member (..),
    Role (..),
    Attachment (..),
    StickerItem (..),
    Embed (..),
    EmbedAuthor (..),
    MessageReference (..),
    ReferenceType (..),
    MessageType (..),
    MessageSnapshot (..),
    SnapshotMessage (..),
    MessageObject (..),
    ChannelType (..),
    Channel (..),
    Overwrite (..),
    OverwriteType (..),
    Guild (..),
    GuildCreate (..),
    MemberUpdate (..),
    ActiveThreads (..),
    Emoji (..),
    Reaction (..),
    MessageDeletion (..),
    TypingStart (..),
    Ready (..),
    GatewayBot (..),
    SessionStarts (..),
    GuildGone (..),
    snowflakeText,
    snowflakeAt,
    sentAt,
    attachmentsOf,
    discordJSONOptions,
) where

import Control.Monad ((>=>))
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits qualified as Bits
import Data.Coerce qualified as Coerce
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Data.Time qualified as Time
import Data.Time.Clock.POSIX qualified as Time.POSIX
import Data.Word qualified as Word
import GHC.Generics qualified as Generics

-- | Discord's ids, which its JSON spells as strings of digits, since they outgrow JavaScript's integers.
newtype Snowflake = Snowflake Word.Word64
    deriving (Eq, Ord, Show)

instance Aeson.FromJSON Snowflake where
    parseJSON = Aeson.withText "snowflake" \text -> case Text.Read.decimal text of
        Right (number, "") -> pure (Snowflake number)
        _ -> fail ("not a snowflake: " <> Text.unpack text)

instance Aeson.ToJSON Snowflake where
    toJSON = Aeson.toJSON . snowflakeText

-- | The first snowflake Discord could make at the time, whose top bits are the milliseconds since Discord's epoch, 2015's start (<https://discord.com/developers/docs/reference#snowflakes>).
snowflakeAt :: Time.UTCTime -> Word.Word64
snowflakeAt time = fromIntegral (max 0 (floor (Time.POSIX.utcTimeToPOSIXSeconds time * 1000) - 1420070400000 :: Integer)) `Bits.shiftL` 22

-- | When a message was sent, which its id says.
sentAt :: MessageID -> Time.UTCTime
sentAt (MessageID snowflake) = Time.POSIX.posixSecondsToUTCTime (fromIntegral ((snowflake `Bits.shiftR` 22) + 1420070400000) / 1000)

-- | An id as Discord's paths and JSON spell it.
snowflakeText :: forall id. (Coerce.Coercible id Word.Word64) => id -> Text.Text
snowflakeText = Text.pack . show . Coerce.coerce @id @Word.Word64

-- | The ID of a guild.
newtype GuildID = GuildID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | The ID of a channel.
newtype ChannelID = ChannelID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | The ID of a message.
newtype MessageID = MessageID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | The ID of a user.
newtype UserID = UserID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | The ID of a role.
newtype RoleID = RoleID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | The ID of an emoji.
newtype EmojiID = EmojiID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | The ID of an attachment.
newtype AttachmentID = AttachmentID Word.Word64
    deriving (Eq, Ord, Show)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | A set of permissions, as bits, which Discord's JSON spells as a string of digits: <https://discord.com/developers/docs/topics/permissions>.
newtype Permissions = Permissions Word.Word64
    deriving (Eq, Show)
    deriving newtype (Bits.Bits)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via Snowflake

-- | Discord's fields are snake case, and a field it leaves out is a 'Nothing'.
discordJSONOptions :: Aeson.Options
discordJSONOptions = Aeson.defaultOptions{Aeson.fieldLabelModifier = Aeson.camelTo2 '_', Aeson.omitNothingFields = True}

-- | <https://discord.com/developers/docs/resources/user#user-object>
data User = User {id :: UserID, username :: Text.Text, globalName :: Maybe Text.Text, bot :: Maybe Bool}
    deriving (Eq, Show, Generics.Generic)

-- | <https://discord.com/developers/docs/resources/guild#guild-member-object>: in a guild's messages and reactions, and from the API.
data Member = Member {user :: Maybe User, nick :: Maybe Text.Text, roles :: [RoleID]}
    deriving (Eq, Show, Generics.Generic)

-- | Of a guild, whose own id is its @\@everyone@ role's.
data Role = Role {id :: RoleID, name :: Text.Text, permissions :: Permissions}
    deriving (Eq, Show, Generics.Generic)

-- | A file attached to a message, a picture's with its size in pixels.
data Attachment = Attachment {id :: AttachmentID, filename :: Text.Text, size :: Int, url :: Text.Text, proxyURL :: Text.Text, contentType :: Maybe Text.Text, width :: Maybe Int, height :: Maybe Int}
    deriving (Eq, Show, Generics.Generic)

-- | A sticker on a message.
data StickerItem = StickerItem {id :: Snowflake, name :: Text.Text}
    deriving (Eq, Show, Generics.Generic)

-- | An embed of a message.
data Embed = Embed {title :: Maybe Text.Text, author :: Maybe EmbedAuthor}
    deriving (Eq, Show, Generics.Generic)

-- | The author of an embed.
newtype EmbedAuthor = EmbedAuthor {name :: Text.Text}
    deriving (Eq, Show, Generics.Generic)

-- | A reply unless Discord says otherwise (<https://discord.com/developers/docs/resources/message#message-reference-types>).
data MessageReference = MessageReference {type_ :: Maybe ReferenceType, messageID :: Maybe MessageID, channelID :: Maybe ChannelID}
    deriving (Eq, Show, Generics.Generic)

-- | 0 for the default, as a reply's, 1 for a forward's.
newtype ReferenceType = ReferenceType Int
    deriving (Eq, Show)
    deriving newtype (Aeson.FromJSON, Aeson.ToJSON)

-- | <https://discord.com/developers/docs/resources/message#message-object-message-types>: 6 is the notice of a pin.
newtype MessageType = MessageType Int
    deriving (Eq, Show)
    deriving newtype (Aeson.FromJSON, Aeson.ToJSON)

-- | A forwarded message, as its forward holds it (<https://discord.com/developers/docs/resources/message#message-snapshot-object>).
newtype MessageSnapshot = MessageSnapshot {message :: SnapshotMessage}
    deriving (Eq, Show, Generics.Generic)

-- | Of the fields Discord gives a forwarded message, those the agent reads, named apart from a 'MessageObject''s, so that an update of either names one type.
data SnapshotMessage = SnapshotMessage
    { forwardedContent :: Text.Text
    , forwardedMentions :: [User]
    , forwardedAttachments :: [Attachment]
    , forwardedEmbeds :: [Embed]
    , forwardedStickerItems :: Maybe [StickerItem]
    }
    deriving (Eq, Show, Generics.Generic)

-- | <https://discord.com/developers/docs/resources/message#message-object>. The gateway's @MESSAGE_CREATE@ adds @guild_id@ and @member@. Of a reply, @mentions@ holds the replied-to author only if the reply pings them.
data MessageObject = MessageObject
    { id :: MessageID
    , type_ :: MessageType
    , channelID :: ChannelID
    , guildID :: Maybe GuildID
    , author :: User
    , member :: Maybe Member
    , content :: Text.Text
    , timestamp :: Time.UTCTime
    , editedTimestamp :: Maybe Time.UTCTime
    , mentionEveryone :: Bool
    , mentions :: [User]
    , mentionRoles :: [RoleID]
    , attachments :: [Attachment]
    , embeds :: [Embed]
    , stickerItems :: Maybe [StickerItem]
    , messageReference :: Maybe MessageReference
    , referencedMessage :: Maybe MessageObject
    , messageSnapshots :: Maybe [MessageSnapshot]
    , webhookID :: Maybe Snowflake
    , applicationID :: Maybe Snowflake
    }
    deriving (Eq, Show, Generics.Generic)

-- | The message's files, or those of the one that it forwards.
attachmentsOf :: MessageObject -> [Attachment]
attachmentsOf message = message.attachments <> concat [snapshot.message.forwardedAttachments | snapshot <- concat message.messageSnapshots]

-- | <https://discord.com/developers/docs/resources/channel#channel-object-channel-types>
newtype ChannelType = ChannelType Int
    deriving (Eq, Ord, Show)
    deriving newtype (Aeson.FromJSON, Aeson.ToJSON)

-- | A thread's parent is the channel it's in; a guild channel's, its category.
data Channel = Channel
    { id :: ChannelID
    , type_ :: ChannelType
    , name :: Maybe Text.Text
    , guildID :: Maybe GuildID
    , parentID :: Maybe ChannelID
    , topic :: Maybe Text.Text
    , permissionOverwrites :: Maybe [Overwrite]
    , lastMessageID :: Maybe MessageID
    -- ^ The newest message's, if any, which may since have been deleted.
    , recipients :: Maybe [User]
    -- ^ Whom the direct messages are with.
    }
    deriving (Eq, Show, Generics.Generic)

-- | A channel's change to the permissions of a role or a member, whichever the id is: <https://discord.com/developers/docs/resources/channel#overwrite-object>.
data Overwrite = Overwrite {id :: Snowflake, type_ :: OverwriteType, allow :: Permissions, deny :: Permissions}
    deriving (Eq, Show, Generics.Generic)

-- | What a permission overwrite is for.
data OverwriteType = RoleOverwrite | MemberOverwrite
    deriving (Eq, Show)

instance Aeson.FromJSON OverwriteType where
    parseJSON =
        Aeson.parseJSON @Int >=> \case
            0 -> pure RoleOverwrite
            1 -> pure MemberOverwrite
            other -> fail ("not an overwrite's type: " <> show other)

instance Aeson.ToJSON OverwriteType where
    toJSON = \case
        RoleOverwrite -> Aeson.toJSON @Int 0
        MemberOverwrite -> Aeson.toJSON @Int 1

-- | <https://discord.com/developers/docs/resources/guild#guild-object>
data Guild = Guild {id :: GuildID, name :: Text.Text, ownerID :: UserID, roles :: [Role], emojis :: [Emoji]}
    deriving (Eq, Show, Generics.Generic)

-- | The gateway's @GUILD_CREATE@: the guild, with its channels and the threads active in it, which lack their @guild_id@ there.
data GuildCreate = GuildCreate {guild :: Guild, channels :: [Channel], threads :: [Channel]}
    deriving (Eq, Show)

-- | The gateway's @GUILD_MEMBER_UPDATE@: a member's roles after a change. The bot always hears of its own.
data MemberUpdate = MemberUpdate {guildID :: GuildID, user :: User, roles :: [RoleID]}
    deriving (Eq, Show, Generics.Generic)

-- | <https://discord.com/developers/docs/resources/guild#list-active-guild-threads>
newtype ActiveThreads = ActiveThreads {threads :: [Channel]}
    deriving (Eq, Show, Generics.Generic)

-- | A custom emoji has an id; a Unicode one only its name, the emoji itself.
data Emoji = Emoji {id :: Maybe EmojiID, name :: Maybe Text.Text, animated :: Maybe Bool}
    deriving (Eq, Show, Generics.Generic)

-- | The gateway's @MESSAGE_REACTION_ADD@ and @MESSAGE_REACTION_REMOVE@. Only an addition says whose message it is, and only in a guild who reacted.
data Reaction = Reaction
    { userID :: UserID
    , channelID :: ChannelID
    , messageID :: MessageID
    , guildID :: Maybe GuildID
    , member :: Maybe Member
    , emoji :: Emoji
    , messageAuthorID :: Maybe UserID
    }
    deriving (Eq, Show, Generics.Generic)

-- | The gateway's @MESSAGE_DELETE@: which message went, and nothing of what it was.
data MessageDeletion = MessageDeletion {id :: MessageID, channelID :: ChannelID, guildID :: Maybe GuildID}
    deriving (Eq, Show, Generics.Generic)

-- | The gateway's @TYPING_START@.
data TypingStart = TypingStart {channelID :: ChannelID, userID :: UserID, guildID :: Maybe GuildID}
    deriving (Eq, Show, Generics.Generic)

-- | The gateway's @GUILD_DELETE@: the bot has left the guild, or, if it is unavailable, Discord has lost it for a while. In @READY@, a guild whose @GUILD_CREATE@ is to come.
data GuildGone = GuildGone {id :: GuildID, unavailable :: Maybe Bool}
    deriving (Eq, Show, Generics.Generic)

-- | The gateway's @READY@, with what resuming takes.
data Ready = Ready {user :: User, guilds :: [GuildGone], sessionID :: Text.Text, resumeGatewayURL :: Text.Text}
    deriving (Eq, Show, Generics.Generic)

-- | <https://discord.com/developers/docs/events/gateway#get-gateway-bot>
data GatewayBot = GatewayBot {url :: Text.Text, sessionStartLimit :: SessionStarts}
    deriving (Eq, Show, Generics.Generic)

-- | How many times the bot may still identify until its count begins anew, in so many milliseconds. Discord takes the token from a bot that identifies more often.
data SessionStarts = SessionStarts {total :: Int, remaining :: Int, resetAfter :: Int}
    deriving (Eq, Show, Generics.Generic)

instance Aeson.FromJSON User where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON User where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON Member where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Member where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON MemberUpdate where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.FromJSON Role where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Role where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON Attachment where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Attachment where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON StickerItem where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON StickerItem where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON Embed where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Embed where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON EmbedAuthor where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON EmbedAuthor where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON MessageReference where parseJSON = Aeson.genericParseJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.ToJSON MessageReference where toJSON = Aeson.genericToJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.FromJSON MessageObject where parseJSON = Aeson.genericParseJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.ToJSON MessageObject where toJSON = Aeson.genericToJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.FromJSON MessageSnapshot where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON MessageSnapshot where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON SnapshotMessage where parseJSON = Aeson.genericParseJSON discordJSONOptions{Aeson.fieldLabelModifier = forwardedField}
instance Aeson.ToJSON SnapshotMessage where toJSON = Aeson.genericToJSON discordJSONOptions{Aeson.fieldLabelModifier = forwardedField}
instance Aeson.FromJSON Channel where parseJSON = Aeson.genericParseJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.ToJSON Channel where toJSON = Aeson.genericToJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.FromJSON Overwrite where parseJSON = Aeson.genericParseJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.ToJSON Overwrite where toJSON = Aeson.genericToJSON discordJSONOptions{Aeson.fieldLabelModifier = typeField}
instance Aeson.FromJSON Guild where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Guild where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON ActiveThreads where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON ActiveThreads where toJSON = Aeson.genericToJSON discordJSONOptions

instance Aeson.FromJSON GuildCreate where
    parseJSON value = Aeson.withObject "GUILD_CREATE" (\object -> GuildCreate <$> Aeson.parseJSON value <*> object .: "channels" <*> object .: "threads") value

instance Aeson.ToJSON GuildCreate where
    toJSON GuildCreate{guild, channels, threads} = case Aeson.toJSON guild of
        Aeson.Object object -> Aeson.Object (KeyMap.insert "channels" (Aeson.toJSON channels) (KeyMap.insert "threads" (Aeson.toJSON threads) object))
        other -> other
instance Aeson.FromJSON Emoji where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Emoji where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON Reaction where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Reaction where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON MessageDeletion where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON MessageDeletion where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON TypingStart where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON TypingStart where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON GuildGone where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON GuildGone where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON Ready where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON Ready where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON GatewayBot where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON GatewayBot where toJSON = Aeson.genericToJSON discordJSONOptions
instance Aeson.FromJSON SessionStarts where parseJSON = Aeson.genericParseJSON discordJSONOptions
instance Aeson.ToJSON SessionStarts where toJSON = Aeson.genericToJSON discordJSONOptions

forwardedField :: String -> String
forwardedField = Aeson.camelTo2 '_' . drop (length ("forwarded" :: String))

typeField :: String -> String
typeField = \case
    "type_" -> "type"
    other -> Aeson.camelTo2 '_' other
