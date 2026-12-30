-- | What a bot does on Discord, by HTTP: none of it needs a running mirror, which hears of it as of anybody's doings.
module Haskcord.Send (say, reply, react, edit, delete, startThread, archiveThread, showTyping, files) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Haskcord.Event (Action (..), Event (..))
import Haskcord.Event qualified as Event
import Haskcord.Internal.Destination
import Haskcord.Internal.Directory
import Haskcord.Internal.Object
import Haskcord.Internal.Picture
import Haskcord.Internal.Rest hiding (account)
import Haskcord.Internal.Text
import Network.HTTP.Types qualified as HTTP.Types

-- | Sends the text to a channel or a person, written @#channel@, @Server#channel@ or @\@username@, by name or id, and gives the messages that it took. Long text is split at paragraphs or lines, and a code block that is cut is closed and reopened. The files go with the first message.
--
-- Names in the text become Discord's markup: @\@user@, @\@role@, @#channel@ and @:emoji:@. It pings the people that it mentions, never a role or everyone.
say :: Account -> Text -> Text -> [Upload] -> IO (Either Failure [MessageID])
say account written text uploads = runExceptT do
    channel <- ExceptT (channelWritten account written)
    ExceptT (send account channel Nothing text uploads)

-- | `say` in answer to the message, which pings who sent it.
reply :: Account -> Event -> Text -> [Upload] -> IO (Either Failure [MessageID])
reply account event = send account event.channel.id (Just event.message)

-- | Reacts to the message with an emoji, or with one of the server's own, as @:name:@.
react :: Account -> Event -> Text -> IO (Either Failure ())
react account event emoji = runExceptT do
    server <- ExceptT (channelGuild account event.channel.id)
    marked <- ExceptT (markupIn account (pure (Right server)) emoji)
    -- a custom one's markup is <:name:id>
    let bare = Text.dropAround (`elem` ("<>" :: String)) marked
        name = if bare == marked then emoji else Text.drop 1 (snd (Text.breakOn ":" bare))
    ExceptT (requestEmpty account (onMessage HTTP.Types.methodPut event ["reactions", name, "@me"]))

-- | Replaces the text of one of the bot's own messages.
edit :: Account -> Event -> Text -> IO (Either Failure ())
edit account event text = runExceptT do
    server <- ExceptT (channelGuild account event.channel.id)
    marked <- ExceptT (markupIn account (pure (Right server)) text)
    if discordLength marked > messageLimit
        then throwE TooLongForOneMessage{length = discordLength marked}
        else ExceptT (requestEmpty account (onMessage HTTP.Types.methodPatch event []){body = Just (Aeson.object ["content" .= marked, "allowed_mentions" .= allowedMentions])})

delete :: Account -> Event -> IO (Either Failure ())
delete account event = requestEmpty account (onMessage HTTP.Types.methodDelete event [])

-- | A public thread of the name on the message.
startThread :: Account -> Event -> Text -> IO (Either Failure ChannelID)
startThread account event name = fmap (\thread -> (thread :: Channel).id) <$> requestDecoded account (onMessage HTTP.Types.methodPost event ["threads"]){body = Just (Aeson.object ["name" .= name])}

-- | Archives the thread, which a new message in it opens again. The bot needs the permission Manage Threads, unless it started the thread.
archiveThread :: Account -> ChannelID -> IO (Either Failure ())
archiveThread account thread = requestEmpty account (get ["channels", snowflakeText thread]){method = HTTP.Types.methodPatch, body = Just (Aeson.object ["archived" .= True])}

-- | Shows the bot typing in the channel, for ten seconds or until it sends something there.
showTyping :: Account -> ChannelID -> IO (Either Failure ())
showTyping account channel = requestEmpty account (get ["channels", snowflakeText channel, "typing"]){method = HTTP.Types.methodPost}

-- | The files of the message, each with its name. Discord is asked for the message again, since the URLs that came with it don't last.
files :: Account -> Event -> IO (Either Failure [(Event.Attachment, ByteString)])
files account event = runExceptT do
    message <- ExceptT (messageAgain account event)
    traverse (\(attachment, now) -> (attachment,) <$> ExceptT (download now.url)) (stillThere message event)

messageAgain :: Account -> Event -> IO (Either Failure MessageObject)
messageAgain account event = requestDecoded account (onMessage HTTP.Types.methodGet event [])

-- | The files that the message had when it was heard, as Discord has them now.
stillThere :: MessageObject -> Event -> [(Event.Attachment, Attachment)]
stillThere message event = case event.what of
    Said{attachments} -> [(attachment, now) | attachment <- attachments, now <- attachmentsOf message, now.id == attachment.id]
    _ -> []

onMessage :: HTTP.Types.Method -> Event -> [Text] -> DiscordRequest
onMessage method event further = (get (["channels", snowflakeText event.channel.id, "messages", snowflakeText event.message] <> further)){method}

channelWritten :: Account -> Text -> IO (Either Failure ChannelID)
channelWritten account written = runExceptT case writtenDestination written of
    Nothing -> throwE (unresolved NotADestination)
    Just WrittenChannel{guild, channel} -> do
        guilds <- ExceptT (servers account)
        channels <- concat <$> traverse (ExceptT . sendableChannels account) guilds
        (.id) <$> named (findChannel channels guild channel)
    Just (WrittenUser name) -> do
        users <- ExceptT (guildUsers account)
        user <- named (resolveUser users name)
        (\channel -> (channel :: Channel).id) <$> ExceptT (requestDecoded account (post ["users", "@me", "channels"] (Aeson.object ["recipient_id" .= user.id])))
  where
    unresolved = UnresolvedDestination written
    named :: Either Unresolved found -> ExceptT Failure IO found
    named = either (throwE . unresolved) pure

send :: Account -> ChannelID -> Maybe MessageID -> Text -> [Upload] -> IO (Either Failure [MessageID])
send account channel answered text uploads = runExceptT do
    server <- ExceptT (channelGuild account channel)
    marked <- ExceptT (markupIn account (pure (Right server)) text)
    case splitMessage messageLimit marked of
        [] | null uploads -> throwE EmptyMessage
        [] -> sending [("", uploads)]
        first : rest -> sending ((first, uploads) : map (,[]) rest)
  where
    sending parts = ExceptT (go [] parts)
      where
        go sent = \case
            [] -> pure (Right (reverse sent))
            (content, attached) : rest ->
                requestDecoded account (post ["channels", snowflakeText channel, "messages"] (payload content attached)){uploads = attached} >>= \case
                    Right message -> go ((message :: MessageObject).id : sent) rest
                    Left cause -> pure (Left if null sent then cause else PartlySent{sent = reverse sent, parts = length parts, cause})
    payload content attached =
        Aeson.object $
            ["content" .= content | not (Text.null content)]
                <> ["allowed_mentions" .= allowedMentions]
                <> ["message_reference" .= Aeson.object ["message_id" .= message] | Just message <- [answered]]
                <> attachmentsField attached

allowedMentions :: Aeson.Value
allowedMentions = Aeson.object ["parse" .= ["users" :: Text], "replied_user" .= True]
