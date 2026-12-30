-- | Posting through a channel's webhook, under any name, with no bot (<https://discord.com/developers/docs/resources/webhook#execute-webhook>).
--
-- Meant to be imported qualified, as @Webhook@.
module Haskcord.Webhook (URL (..), Place (..), post) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Text qualified as Text
import Haskcord.Internal.Object
import Haskcord.Internal.Rest hiding (post)
import Haskcord.Internal.Text
import Network.HTTP.Types qualified as HTTP.Types

-- | The webhook's URL as Discord gives it, which is all it takes to post: a secret, so it has no 'Show'.
newtype URL = URL Text.Text

-- | The webhook's channel, a thread of it, which opens if it was archived, or, in a forum, a new thread of the name, cut at Discord's 100 characters, which the message starts.
data Place = InChannel | InThread ChannelID | NewThread Text.Text

-- | Posts the text under the name, in as many messages as it takes, the files on the first, and gives their channel, which is the thread's if they are in one, and their ids. The text is Discord's markup: no name in it is looked up, so a mention is written @<\@id>@. It pings the users that it mentions, never a role or everyone.
post :: URL -> Text.Text -> Place -> Text.Text -> [Upload] -> IO (Either Failure (ChannelID, [MessageID]))
post url name place text uploads = case splitMessage messageLimit text of
    [] | null uploads -> pure (Left EmptyMessage)
    [] -> posting "" []
    first : rest -> posting first rest
  where
    posting first rest =
        execute url name place first uploads >>= \case
            Left failure -> pure (Left failure)
            Right message -> following message.channelID (length rest + 1) [message.id] rest
    following channel parts sent = \case
        [] -> pure (Right (channel, reverse sent))
        part : rest ->
            execute url name (case place of InChannel -> InChannel; _ -> InThread channel) part [] >>= \case
                Left cause -> pure (Left PartlySent{sent = reverse sent, parts, cause})
                Right message -> following channel parts (message.id : sent) rest

execute :: URL -> Text.Text -> Place -> Text.Text -> [Upload] -> IO (Either Failure MessageObject)
execute (URL url) name place text uploads =
    (>>= decodeBody)
        <$> requestAt
            url
            []
            DiscordRequest
                { method = HTTP.Types.methodPost
                , path = []
                , query = ("wait", "true") : [("thread_id", snowflakeText thread) | InThread thread <- [place]]
                , body =
                    Just . Aeson.object $
                        ["username" .= username name, "allowed_mentions" .= Aeson.object ["parse" .= ["users" :: Text.Text]]]
                            <> ["thread_name" .= Text.take 100 title | NewThread title <- [place]]
                            <> ["content" .= text | not (Text.null text)]
                            <> attachmentsField uploads
                , uploads
                }

-- | The name as Discord takes it for a webhook's message: at most 80 characters, without the words it refuses.
username :: Text.Text -> Text.Text
username name = if Text.null allowed then "webhook" else allowed
  where
    allowed = Text.strip (Text.take 80 (Text.unwords (filter (not . refused) (Text.words name))))
    refused word = any (`Text.isInfixOf` Text.toLower word) ["discord", "clyde"]
