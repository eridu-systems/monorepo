-- | Scintilla: answers DMs and pings on Discord with what BeeLLM says, and keeps each channel's last turns in memory.
--
-- Her bot needs the message content intent in Discord's developer portal.
module Main (main) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Char qualified as Char
import Data.Foldable (traverse_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Discord
import Discord.Requests qualified as Requests
import Discord.Types
import Network.HTTP.Client qualified as HTTP
import Options.Applicative qualified as Options
import System.Exit (die)
import System.IO (hSetEncoding, stderr, utf8)

data Turn = Turn {role :: Text, content :: Text}

instance Aeson.ToJSON Turn where
    toJSON turn = Aeson.object ["role" .= turn.role, "content" .= turn.content]

type Histories = Map.Map ChannelId [Turn]

guild :: GuildId
guild = DiscordId (Snowflake (read "@discordServer@"))

historyTurns :: Int
historyTurns = 50

main :: IO ()
main = do
    hSetEncoding stderr utf8
    (tokenFile, server) <- Options.execParser (Options.info (options Options.<**> Options.helper) (Options.progDesc "Scintilla, the bee on Discord"))
    token <- Text.strip <$> Text.IO.readFile tokenFile
    llama <- HTTP.parseUrlThrow ("POST " <> server <> "/v1/chat/completions")
    manager <- HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 300_000_000}
    histories <- newMVar Map.empty
    stopped <-
        runDiscord
            def
                { discordToken = token
                , discordOnEvent = \case
                    MessageCreate message -> hear (complete manager llama) histories message
                    _ -> pure ()
                , discordOnLog = say
                }
    die (Text.unpack stopped)
  where
    options =
        (,)
            <$> Options.strArgument (Options.metavar "TOKEN-FILE" <> Options.help "The file of the bot's token")
            <*> Options.strArgument (Options.metavar "LLAMA-SERVER-URL" <> Options.help "The llama-server that has the model")

say :: Text -> IO ()
say = Text.IO.hPutStrLn stderr

hear :: ([Turn] -> IO Text) -> MVar Histories -> Message -> DiscordHandler ()
hear model histories message = do
    me <- cacheCurrentUser <$> readCache
    pinged <- if message.messageAuthor.userId == me.userId then pure False else addressed me message
    let text = said message
    when (pinged && not (Text.null text)) do
        reply <- liftIO (modifyMVar histories (buzz model message.messageChannelId text))
        traverse_ (answer message . splitMood) reply

-- | A DM, or a message of the guild that mentions her or a role she has. A reply that pings her mentions her.
addressed :: User -> Message -> DiscordHandler Bool
addressed me message = case message.messageGuildId of
    Nothing -> pure True
    Just place
        | place /= guild -> pure False
        | any (\user -> user.userId == me.userId) message.messageMentions -> pure True
        | null message.messageMentionRoles -> pure False
        | otherwise -> either (const False) (any (`elem` message.messageMentionRoles) . (.memberRoles)) <$> restCall (Requests.GetGuildMember guild me.userId)

answer :: Message -> (Maybe Text, Text) -> DiscordHandler ()
answer message (mood, text) = do
    traverse_ (attempt . Requests.CreateReaction (message.messageChannelId, message.messageId) . moodEmoji) mood
    unless (Text.null (Text.strip text)) . attempt . Requests.CreateMessageDetailed message.messageChannelId $
        def
            { Requests.messageDetailedContent = Text.take 2000 text
            , Requests.messageDetailedAllowedMentions = Just def{mentionRoles = False}
            , Requests.messageDetailedReference = Just def{referenceMessageId = Just message.messageId}
            }
  where
    attempt request = restCall request >>= either (liftIO . say . ("Discord refused: " <>) . Text.show) (const (pure ()))

moodEmoji :: Text -> Text
moodEmoji = \case
    "happy" -> "😊"
    "loving" -> "💛"
    "sad" -> "😢"
    "angry" -> "😡"
    "confused" -> "😵\8205💫"
    _ -> "🐝"

-- | What the message says to her: mentions of people as names, and of bots and roles not at all.
said :: Message -> Text
said message = Text.strip (dropRoleMentions (foldr nameMention message.messageContent message.messageMentions))
  where
    nameMention user = Text.replace ("<@" <> number <> ">") name . Text.replace ("<@!" <> number <> ">") name
      where
        number = Text.show user.userId
        name = if user.userIsBot then "" else "@" <> fromMaybe user.userName user.userGlobalName

dropRoleMentions :: Text -> Text
dropRoleMentions text = case Text.breakOn "<@&" text of
    (_, "") -> text
    (preceding, mention) -> case Text.breakOn ">" mention of
        (_, "") -> text
        (_, following) -> preceding <> dropRoleMentions (Text.drop 1 following)

-- | The model's reply and the histories with it. A history that the model refuses, as one longer than its context, is forgotten, and the message is answered alone.
buzz :: ([Turn] -> IO Text) -> ChannelId -> Text -> Histories -> IO (Histories, Maybe Text)
buzz model channel text histories = attempt (Map.findWithDefault [] channel histories)
  where
    attempt history = do
        let turns = history <> [Turn "user" text]
        try (model turns) >>= \case
            Right reply -> pure (Map.insert channel (lastTurns (turns <> [Turn "assistant" reply])) histories, Just reply)
            Left (why :: SomeException) -> do
                say ("the model failed: " <> Text.pack (displayException why))
                if null history then pure (histories, Nothing) else attempt []
    lastTurns turns = drop (length turns - historyTurns) turns

-- | Her replies start with a tag such as @[happy:high]@.
splitMood :: Text -> (Maybe Text, Text)
splitMood reply = fromMaybe (Nothing, reply) do
    (mood, afterMood) <- word =<< Text.stripPrefix "[" reply
    (_, afterTone) <- word =<< Text.stripPrefix ":" afterMood
    text <- Text.stripPrefix "]" afterTone
    pure (Just mood, Text.stripStart text)
  where
    word text = case Text.span Char.isAlphaNum text of
        ("", _) -> Nothing
        split -> Just split

complete :: HTTP.Manager -> HTTP.Request -> [Turn] -> IO Text
complete manager llama turns = do
    let body = Aeson.object ["messages" .= turns, "temperature" .= (0.8 :: Double), "max_tokens" .= (200 :: Int)]
    response <- HTTP.httpLbs llama{HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode body), HTTP.requestHeaders = [("content-type", "application/json")]} manager
    either (ioError . userError) pure (Aeson.eitherDecode (HTTP.responseBody response) >>= Aeson.Types.parseEither content)
  where
    content = Aeson.withObject "completion" \completion ->
        completion .: "choices" >>= \case
            choice : _ -> choice .: "message" >>= (.: "content")
            [] -> fail "no choices"
