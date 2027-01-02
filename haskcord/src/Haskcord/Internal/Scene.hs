-- | What a mirror knows of the names on Discord, and messages as it reads them with these.
module Haskcord.Internal.Scene (
    Scene (..),
    emptyScene,
    channelOf,
    personOf,
    isOwn,
    said,
    readableIn,
    emojiName,
    mentionedChannels,
) where

import Control.Applicative ((<|>))
import Control.Monad (join)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Haskcord.Event (Action (..), Answered (..), Person (..), Ping (..), Who (..))
import Haskcord.Event qualified as Event
import Haskcord.Internal.Object
import Haskcord.Internal.Text

data Scene = Scene
    { self :: Maybe User
    , serverNames :: Map GuildID Text
    , places :: Map ChannelID Channel
    , roleNames :: Map RoleID Text
    , ownRoles :: Map GuildID [RoleID]
    , people :: Map UserID User
    , nicknames :: Map (GuildID, UserID) (Maybe Text)
    -- ^ Of those whose nickname in the server is known, or that they have none.
    }

emptyScene :: Scene
emptyScene = Scene{self = Nothing, serverNames = Map.empty, places = Map.empty, roleNames = Map.empty, ownRoles = Map.empty, people = Map.empty, nicknames = Map.empty}

channelOf :: Scene -> Maybe GuildID -> ChannelID -> Event.Channel
channelOf scene server channel = Event.Channel{id = channel, name = named channel, server, within = named <$> (known channel >>= inThread)}
  where
    known = (`Map.lookup` scene.places)
    inThread found = if found.type_ `elem` map ChannelType [10, 11, 12] then found.parentID else Nothing
    named place = case server of
        Nothing -> "@" <> maybe (snowflakeText place) (Text.intercalate ", " . map (.username)) (known place >>= (.recipients))
        Just guild -> (if Map.size scene.serverNames > 1 then fromMaybe (snowflakeText guild) (Map.lookup guild scene.serverNames) else "") <> "#" <> fromMaybe (snowflakeText place) (known place >>= (.name))

-- | What the user is called in the server, or outside of one.
nameIn :: Scene -> Maybe GuildID -> User -> Text
nameIn scene server user = fromMaybe user.username (join (server >>= \guild -> Map.lookup (guild, user.id) scene.nicknames) <|> user.globalName)

personOf :: Scene -> Maybe GuildID -> User -> Person
personOf scene server user = Person{id = user.id, name = nameIn scene server user, who}
  where
    who
        | isOwn scene user.id = You
        | user.bot == Just True = App
        | otherwise = Human

authorOf :: Scene -> Maybe GuildID -> MessageObject -> Person
authorOf scene server message
    | isJust message.webhookID && message.webhookID /= message.applicationID = Person{id = message.author.id, name = message.author.username, who = Webhook}
    | otherwise = personOf scene server message.author

isOwn :: Scene -> UserID -> Bool
isOwn scene user = Just user == ((.id) <$> scene.self)

-- | Who sent the message, and what it says, given whether it mentions a role of the bot's and its attachments, each with its line. A forward says what the forwarded message does.
said :: Scene -> Bool -> Maybe GuildID -> [(Event.Attachment, Text)] -> MessageObject -> (Person, Action)
said scene pingsRole server attachments message = (author, Said{text = Text.intercalate "\n" (filter (not . Text.null) (words' : notes <> map snd attachments)), answers, forwarded = isJust forward, pings = if pinged then Just (if quietly then Quiet else Loud) else Nothing, addressed = not (null message.mentions && null message.mentionRoles), attachments = map fst attachments})
  where
    author = authorOf scene server message
    forward = case (message.messageReference, message.messageSnapshots) of
        (Just MessageReference{type_ = Just (ReferenceType 1)}, Just (MessageSnapshot{message = snapshot} : _)) -> Just snapshot
        _ -> Nothing
    answers = case message.messageReference of
        Just MessageReference{messageID = Just answered} | not (isJust forward) -> Just Answered{message = answered, by = authorOf scene server <$> message.referencedMessage, text = (\referenced -> readableIn scene server referenced.mentions referenced.content) <$> message.referencedMessage}
        _ -> Nothing
    pinged =
        author.who /= You
            && ( server == Nothing
                    || any (isOwn scene . (.id)) message.mentions
                    -- A person can turn a reply's ping off, to leave the bot be.
                    || (author.who /= Human && maybe False (isOwn scene . (.author.id)) message.referencedMessage)
                    || pingsRole
               )
    quietly = not (null own) && all ((`elem` [".", " .", "\n."]) . Text.takeEnd 2) own
    own = [before | mark <- ownMarks, (before, _) <- Text.breakOnAll mark message.content]
    ownMarks = concat [["<@" <> snowflakeText user.id <> ">", "<@!" <> snowflakeText user.id <> ">"] | Just user <- [scene.self]] <> ["<@&" <> snowflakeText role <> ">" | Just guild <- [server], role <- Map.findWithDefault [] guild scene.ownRoles]
    (content, mentions, embeds, stickers) = case forward of
        Just snapshot -> (snapshot.forwardedContent, snapshot.forwardedMentions, snapshot.forwardedEmbeds, snapshot.forwardedStickerItems)
        Nothing -> (message.content, message.mentions, message.embeds, message.stickerItems)
    readableContent = readableIn scene server mentions content
    notice = systemNotice (nameIn scene server) message
    words' = maybe readableContent (\done -> "[" <> done <> (if Text.null content then "" else ": " <> readableContent) <> "]") notice
    notes =
        ["[sticker " <> sticker.name <> "]" | sticker <- fromMaybe [] stickers]
            <> ["[embed: " <> title <> "]" | embed <- embeds, Just title <- [embed.title <|> ((.name) <$> embed.author)]]

-- | Discord's markup with the names of what it mentions, given the users that the message does.
readableIn :: Scene -> Maybe GuildID -> [User] -> Text -> Text
readableIn scene server mentions =
    readable
        MentionNames
            { users = Map.fromList [(word, nameIn scene server user) | user <- mentions, let UserID word = user.id]
            , channels = Map.fromList [(word, name) | (ChannelID word, Channel{name = Just name}) <- Map.toList scene.places]
            , roles = Map.fromList [(word, name) | (RoleID word, name) <- Map.toList scene.roleNames]
            }

-- | What a message that Discord writes itself says its author did, given what users are called. The content of such a message, if it has any, is the name of a channel or thread, or a number of boosts.
systemNotice :: (User -> Text) -> MessageObject -> Maybe Text
systemNotice nameOf message = case message.type_ of
    MessageType 1 -> Just ("added " <> mentioned)
    MessageType 2 -> Just ("removed " <> mentioned)
    MessageType 3 -> Just "started a call"
    MessageType 4 -> Just "renamed the channel"
    MessageType 5 -> Just "changed the channel's icon"
    MessageType 6 -> Just "pinned a message"
    MessageType 7 -> Just "joined the server"
    MessageType 8 -> Just "boosted the server"
    MessageType tier | tier `elem` [9, 10, 11] -> Just ("boosted the server to level " <> Text.pack (show (tier - 8)))
    MessageType 12 -> Just "followed an announcement channel here"
    MessageType 18 -> Just "started a thread"
    _ -> Nothing
  where
    mentioned = Text.intercalate ", " (nameOf <$> message.mentions)

emojiName :: Emoji -> Text
emojiName = \case
    Emoji{id = Just _, name = Just name} -> ":" <> name <> ":"
    Emoji{name} -> fromMaybe "?" name

mentionedChannels :: Text -> [ChannelID]
mentionedChannels text = List.unfoldr next text
  where
    next remaining = case Text.breakOn "<#" remaining of
        (_, "") -> Nothing
        (_, linked) ->
            let after = Text.drop 2 linked
             in case Text.Read.decimal after of
                    Right (word, rest) -> Just (ChannelID word, rest)
                    Left _ -> next after
