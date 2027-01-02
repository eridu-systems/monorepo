-- | What happens on Discord, as a mirror appends it to a ledger: with the names of things for who reads it, and their ids for what acts on them.
--
-- In the ledger's event, a field that begins with a dot is for programs, and the others are for who reads it.
module Haskcord.Event (
    Event (..),
    Action (..),
    Ping (..),
    Channel (..),
    Person (..),
    Who (..),
    Answered (..),
    Attachment (..),
    Typing (..),

    -- * In the ledger
    recorded,
    happening,
    happened,
    typed,
    typing,

    -- * Shared with other events
    timed,
    timeOf,
    blob,
    blobIn,
    showing,
    inWords,
    quote,
    withoutBytes,
) where

import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (ZonedTime, defaultTimeLocale, formatTime, parseTimeM)
import Data.Word (Word64)
import Haskcord.Internal.Object (AttachmentID (..), ChannelID (..), GuildID (..), MessageID (..), UserID (..), snowflakeText)
import Kushim qualified
import Text.Read (readMaybe)

-- | Something that somebody did in a channel, to a message or by sending one. Discord doesn't say who deleted one.
data Event = Event
    { channel :: Channel
    , message :: MessageID
    , by :: Maybe Person
    , at :: ZonedTime
    , what :: Action
    , before :: Maybe Text
    -- ^ What the message said before this happened to it, if the mirror has it.
    }
    deriving (Show)

-- | @\@alice@, or @.\@alice@, which she is to read some time.
data Ping = Loud | Quiet
    deriving (Eq, Show)

data Action
    = Said
        { text :: Text
        -- ^ As a person sees it: mentions by name, and what isn't text in brackets. After it are its files, each in a line: as 'showing' has it, or in brackets if it is too large to keep.
        , answers :: Maybe Answered
        , forwarded :: Bool
        , pings :: Maybe Ping
        -- ^ Whether it is addressed to the account: a direct message, a mention of it or of a role it has, or a reply to it that pings. A bot's reply always does.
        , addressed :: Bool
        -- ^ Whether it mentions a person or a role.
        , attachments :: [Attachment]
        }
    | Edited {text :: Text}
    | Deleted
    | Reacted {emoji :: Text, to :: Maybe Person}
    | Unreacted {emoji :: Text, to :: Maybe Person}
    deriving (Eq, Show)

-- | The name is as one writes it to say something there: @#general@, @Server#general@ for a bot in several servers, or @\@alice@ for direct messages. A thread is in another channel.
data Channel = Channel {id :: ChannelID, name :: Text, server :: Maybe GuildID, within :: Maybe Text}
    deriving (Eq, Show)

-- | Somebody, by what they are called in the server, or outside of one: a nickname, a display name or their username. Others may call themselves the same, so who it is, the id says.
data Person = Person {id :: UserID, name :: Text, who :: Who}
    deriving (Eq, Show)

data Who
    = -- | The account itself.
      You
    | Human
    | App
    | Webhook
    deriving (Eq, Show, Read)

-- | The message that another replies to, or is the notice of the pin of, whose it is and what it says, unless it is deleted.
data Answered = Answered {message :: MessageID, by :: Maybe Person, text :: Maybe Text}
    deriving (Eq, Show)

data Attachment = Attachment {id :: AttachmentID, name :: Text}
    deriving (Eq, Show)

-- | Somebody begins to type in a channel, or still does: Discord says so again every eight to ten seconds, and not that they stopped.
data Typing = Typing {channel :: ChannelID, by :: UserID, at :: ZonedTime}
    deriving (Show)

-- | As the ledger has it, of the kind @discord@: @did@ says what was done to a message, unless it is new.
recorded :: Event -> Kushim.Event
recorded event = Kushim.Event{kind = "discord", header = Map.fromList (("in", event.channel.name) : fields), body = Kushim.Text body}
  where
    fields =
        [("within", place) | Just place <- [event.channel.within]]
            <> [(".channel", snowflakeText event.channel.id), (".message", snowflakeText event.message)]
            <> [(".server", snowflakeText server) | Just server <- [event.channel.server]]
            <> foldMap (\person -> ("by", person.name) : [("bot", "yes") | person.who `elem` [App, Webhook]] <> idOf ".by" person) event.by
            <> timed event.at
            <> [(".before", text) | Just text <- [event.before]]
            <> done
    idOf name person = [(name <> "-id", snowflakeText person.id), (name <> "-who", Text.pack (show person.who))]
    (done, body) = case event.what of
        Said{text, answers, forwarded, pings, addressed, attachments} ->
            ( [("forwarded", "yes") | forwarded]
                <> [(".pings", if ping == Loud then "yes" else "quiet") | Just ping <- [pings]]
                <> [(".addressed", "yes") | addressed]
                <> [(".files", Text.unlines [snowflakeText file.id <> " " <> file.name | file <- attachments]) | not (null attachments)]
                <> foldMap answering answers
            , text
            )
        Edited{text} -> (("did", "edited") : [("was", quote before) | Just before <- [event.before]], text)
        Deleted -> ([("did", "deleted")], maybe "a message" quote event.before)
        Reacted{emoji, to} -> (("did", "reacted") : (".emoji", emoji) : whose to, emoji <> foldMap ((" to " <>) . quote) event.before)
        Unreacted{emoji, to} -> (("did", "unreacted") : (".emoji", emoji) : whose to, emoji <> foldMap ((" to " <>) . quote) event.before)
    whose = foldMap \person -> (".to", person.name) : idOf ".to" person
    answering Answered{message, by, text} =
        (".answers", snowflakeText message)
            : foldMap (\quoted -> [("answers", quote quoted), (".answered", quoted)]) text
                <> foldMap (\person -> (".answered-by", person.name) : idOf ".answered-by" person) by

-- | The start of a text, in one line, for what is about it.
quote :: Text -> Text
quote text = let short = Text.unwords (Text.words text) in if Text.length short > 60 then Text.take 59 short <> "…" else short

-- | What 'recorded' made the event of.
happening :: Kushim.Event -> Maybe Event
happening event
    | event.kind /= "discord" = Nothing
    | otherwise = do
        channel <- Channel . ChannelID <$> number ".channel" <*> known "in" <*> pure (GuildID <$> number ".server") <*> pure (known "within")
        message <- MessageID <$> number ".message"
        at <- timeOf event.header
        what <- case known "did" of
            Nothing -> Just Said{text = event.text, answers, forwarded = has "forwarded", pings = (\ping -> if ping == "quiet" then Quiet else Loud) <$> known ".pings", addressed = has ".addressed", attachments}
            Just "edited" -> Just Edited{text = event.text}
            Just "deleted" -> Just Deleted
            Just "reacted" -> Just Reacted{emoji = fromMaybe "?" (known ".emoji"), to = person ".to" ".to"}
            Just "unreacted" -> Just Unreacted{emoji = fromMaybe "?" (known ".emoji"), to = person ".to" ".to"}
            Just _ -> Nothing
        Just Event{channel, message, by = person "by" ".by", at, what, before = known ".before"}
  where
    known name = Map.lookup name event.header
    has = (`Map.member` event.header)
    number name = known name >>= readMaybe . Text.unpack :: Maybe Word64
    person name ids = Person . UserID <$> number (ids <> "-id") <*> known name <*> (known (ids <> "-who") >>= readMaybe . Text.unpack)
    answers = (\message -> Answered{message = MessageID message, by = person ".answered-by" ".answered-by", text = known ".answered"}) <$> number ".answers"
    attachments = mapMaybe file (foldMap Text.lines (known ".files"))
    file line = let (id', name) = Text.breakOn " " line in (\number' -> Attachment{id = AttachmentID number', name = Text.drop 1 name}) <$> readMaybe (Text.unpack id')

-- | The entries that are what happens, each with its ref.
happened :: [Kushim.Entry] -> [(Kushim.Ref, Event)]
happened entries = [(entry.ref, event) | entry <- entries, Just event <- [happening entry.event]]

-- | As the ledger has it, of the kind @.typing@.
typed :: Typing -> Kushim.Event
typed Typing{channel, by, at} = Kushim.Event{kind = ".typing", header = Map.fromList ([(".channel", snowflakeText channel), (".by-id", snowflakeText by)] <> timed at), body = ""}

typing :: Kushim.Event -> Maybe Typing
typing event
    | event.kind /= ".typing" = Nothing
    | otherwise = Typing . ChannelID <$> number ".channel" <*> (UserID <$> number ".by-id") <*> timeOf event.header
  where
    number name = Map.lookup name event.header >>= readMaybe . Text.unpack :: Maybe Word64

-- | The fields of a time by the clock on the wall: @date@, @at@, and for programs @.sec@ and @.zone@.
timed :: ZonedTime -> [(Text, Text)]
timed time = [("date", as "%Y-%m-%d"), ("at", as "%H:%M"), (".sec", as "%S%Q"), (".zone", as "%z")]
  where
    as format = Text.pack (formatTime defaultTimeLocale format time)

timeOf :: Map Text Text -> Maybe ZonedTime
timeOf header = do
    parts <- traverse (`Map.lookup` header) ["date", "at", ".sec", ".zone"]
    parseTimeM False defaultTimeLocale "%Y-%m-%d %H:%M %S%Q %z" (Text.unpack (Text.unwords parts))

-- | A file as an event of its own. It follows nothing, so its ref is that of what is in it, and the same file is the same event however often it comes.
blob :: Text -> ByteString -> Kushim.Event
blob mediaType bytes = Kushim.Event{kind = ".blob", header = Map.singleton "type" mediaType, body = Kushim.Bytes bytes}

-- | The media type and the bytes of a 'blob', which in older ones are a text in Base64.
blobIn :: Kushim.Event -> Maybe (Text, ByteString)
blobIn event
    | event.kind == ".blob" = (,) <$> Map.lookup "type" event.header <*> content
    | otherwise = Nothing
  where
    content = case event.body of
        Kushim.Bytes bytes -> Just bytes
        Kushim.Text text -> either (const Nothing) Just (Encoding.convertFromBase Encoding.Base64 (encodeUtf8 text))

-- | The 'blob' of the ref as a text has it, as Markdown has a picture: @![goat.png](ref:3f9a…)@.
showing :: Text -> Kushim.Ref -> Text
showing name ref = "![" <> Text.filter (`notElem` ("[]\n" :: String)) name <> "](" <> Kushim.written ref <> ")"

-- | The text with each file in it, or a part of one, as its name alone.
inWords :: Text -> Text
inWords = without "](ref:" (`notElem` (")\n" :: String)) 64 . withoutBytes

-- | The text without the bytes of pictures, which an older ledger has in the text itself.
withoutBytes :: Text -> Text
withoutBytes = without "](data:" (\character -> isAlphaNum character || character `elem` ("+/=;,-." :: String)) 40

without :: Text -> (Char -> Bool) -> Int -> Text -> Text
without opening isPart least text = case Text.breakOn opening text of
    (all', "") -> all'
    (before, found)
        | (target, after) <- Text.span isPart (Text.drop (Text.length opening) found)
        , Text.length target >= least && ")" `Text.isPrefixOf` after ->
            before <> "]" <> without opening isPart least (Text.drop 1 after)
        | otherwise -> before <> opening <> without opening isPart least (Text.drop (Text.length opening) found)
