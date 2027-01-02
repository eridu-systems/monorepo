-- | What "Merkavah.Channel" is made of, with the messages themselves in place of words of them.
module Merkavah.Channel.Internal (
    Served,
    ledgerOf,
    Message (..),
    copyFrom,
    wakeWhen,
    wakeOnNext,
    mentions,
    isIn,

    -- * Speaking
    say,
    reply,
    react,
    forkAfter,
    find,
    findMissed,
    unread,
    channels,
    talk,
    around,

    -- * Parts
    open,
    unreached,
    arriving,
    copying,
    post,
    said,
) where

import Codec.Serialise (Serialise)
import Control.Exception (Exception, Handler (..), IOException, catches, displayException)
import Control.Monad (filterM, forever, guard, unless, void, when, zipWithM)
import Data.Char (isAlphaNum, isHexDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, toList, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day (ModifiedJulianDay), NominalDiffTime, UTCTime (..), diffUTCTime)
import Facetious (ConnectionFailure)
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (RO, RW), Ref, SQLData (..), Transaction, Where (..), ofKind, written)
import Kushim qualified
import Kushim.Stream (Source (..), Stream (..), withStream)
import Merkavah.Agent hiding (wakeWhen)
import Merkavah.Agent qualified as Agent
import Merkavah.Event
import Merkavah.Feed.Source qualified as Source
import Merkavah.Listening (About (..), asNext, deaf, hasOpened, hasRead, missed, newestFifty, passedOn, sinceRead, stretch)
import Merkavah.Listening qualified as Listening
import Merkavah.Moment (Moment, instant, now, sleep)
import Merkavah.Pointing (carried, missing, nowhere, pointed)
import Merkavah.Run (withOwnLedger)
import Merkavah.Viewing (viewed)
import Merkavah.Word (has, isDeferred, mayHave, word)
import System.IO (hPutStrLn, stderr)

-- | A ledger that somebody serves, by their name in the user's file of known servers. It is connected to when it is used.
newtype Served = Served {name :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (Serialise)

ledgerOf :: Text -> Served
ledgerOf = Served

-- | A message that the agent heard: where, and what it is called on the ledger there.
data Message = Message {served :: Served, channel :: Mark, ref :: Ref}
    deriving (Eq, Show)

address :: Served -> Mark -> Text
address served channel = served.name <> "/" <> channel.name

-- | What the channel is called where an agent is told what it hasn't read.
placeOf :: Served -> Mark -> Text
placeOf served channel = channel.name <> " on " <> served.name

-- | Has the agent hear what concerns it on the ledger: what calls it or comes right after its own words, on any mark, with what was said on that line for so long before, and what is said there for so long after that or after its own words, and what is said right off its own messages (`react`). It hears each once and in order, from the first time that this runs on. A ledger that can't be reached is tried again each minute.
copyFrom :: Served -> NominalDiffTime -> (Entry -> Bool) -> Mark -> Agent
copyFrom served window calls branch = Agent \ledger -> do
    let trying failures = do
            begun <- now
            why <-
                ("" <$ open served (\source -> let Agent start = copying source served window calls branch in start ledger))
                    `catches` unreached \why -> Text.pack why <$ hPutStrLn stderr (Text.unpack served.name <> " can't be heard, and is tried again in a minute: " <> why)
            over <- now
            let inARow = if instant over `diffUTCTime` instant begun > 60 then 1 else failures + 1
            -- a server that starts anew is back before that
            when (inARow == 5) (deaf ledger branch served.name (ofKind "heard") ("The ledger " <> served.name <> " can't be heard. It is tried again each minute. " <> why))
            sleep 60
            trying inARow
    trying (0 :: Int)

-- | Handles each way in which a served ledger can't be reached, given why.
unreached :: forall a. (String -> IO a) -> [Handler a]
unreached handle = [Handler \(why :: IOException) -> given why, Handler \(why :: ConnectionFailure) -> given why, Handler \(why :: Kushim.LedgerError) -> given why]
  where
    given :: (Exception why) => why -> IO a
    given why = handle (displayException why)

open :: Served -> (Ledger -> IO a) -> IO a
open served = withOwnLedger ("@" <> Text.unpack served.name)

-- | 'copyFrom' this ledger, which is the served one.
copying :: Ledger -> Served -> NominalDiffTime -> (Entry -> Bool) -> Mark -> Agent
copying source served window calls branch = Agent \ledger -> do
    let come = hears branch served.name
        reached end = Kushim.append Nothing (newEvent ".hears" [(".to", written end)] "") >>= Kushim.mark come
    begun <- Kushim.transact ledger (Kushim.lookup come >>= traverse Kushim.get)
    start <- case begun >>= linked ".to" of
        Just end -> pure (Just end)
        -- the place is kept at once, so that nothing said from now on is missed if the agent stops before it has heard anything
        Nothing -> do
            end <- listToMaybe . map (.ref) <$> Kushim.transact source (Kushim.query (Kushim.newest 1 mempty))
            end <$ Kushim.transact ledger (traverse_ reached end)
    -- The order in which events arrived is one for all marks, so one place in it is enough.
    withStream (arriving (ofKind "said") source start) \stream -> forever do
        next <- stream.next
        for_ next \entry -> do
            (isNow, passed, unheard) <- Kushim.transact source do
                own <- listToMaybe <$> marksOf entry.ref
                place <- maybe (channelOf entry) (pure . Just) own
                isToOwn <- any isOwn <$> traverse Kushim.get (saidOff entry)
                Kushim.at entry.ref
                past <- linePast entry
                -- what is said off a message and on no mark is next to nothing
                let withNext before one = (,one) <$> if null own then pure False else isNext before one
                before <- zipWithM withNext (Nothing : map Just past) past
                this <- withNext (listToMaybe (reverse past)) entry
                let concerning = map snd (passedOn window about before this)
                    passed = [one | one <- if null concerning && isToOwn then [entry] else concerning, not (isOwn one)]
                pure (fst this && not (calls entry), map (place,) passed, [channel | null passed, not (isOwn entry), channel <- toList own])
            -- a file and what is answered may be on another line, so they are looked for where none has been chosen
            (messages, along) <- Kushim.transact source (hearing served passed)
            Kushim.transact ledger do
                bring along
                for_ messages \message -> Kushim.extend branch (if isNow && message.ref == entry.ref then asNext message.event else message.event)
                for_ unheard \channel -> missed branch (placeOf served channel) (heard (address served channel) Nothing entry entry.event.text)
                reached entry.ref
  where
    about (isNow, entry) = About{message = entry.ref, at = timeIn entry, isSaid = True, isOwn = isOwn entry, calls = isNow || calls entry}
    timeIn entry = maybe (UTCTime (ModifiedJulianDay 0) 0) instant (timeOf entry)
    isOwn entry = known "by" entry == Just branch.name
    -- whether it comes right after the agent's own words, given what it comes after, and is to nobody else
    isNext before entry
        | any isOwn before, not (isOwn entry || namesSomebody entry) = all isOwn <$> foldMap (Kushim.query . ofRef) (linked "answers" entry)
        | otherwise = pure False
    -- what was said on the line before it, for twice as long as the window, and the last before that
    linePast entry = pagesTo entry.ref
      where
        pagesTo ref = do
            page <- filter ((/= ref) . (.ref)) <$> Kushim.query (Kushim.newest 101 (Kushim.upTo ref <> ofKind "said"))
            let (earlier, within) = span (\one -> timeIn entry `diffUTCTime` timeIn one >= 2 * window) page
            case page of
                oldest : _ | null earlier -> (<> within) <$> pagesTo oldest.ref
                _ -> pure (take 1 (reverse earlier) <> within)

-- | The events that meet the condition after the one on the ledger, on whichever mark or none, as they arrive.
arriving :: Where -> Ledger -> Maybe Ref -> Source Entry
arriving condition source start = Source \consume -> do
    position <- newIORef (start, [])
    let next =
            readIORef position >>= \case
                (_, entry : later) -> Just entry <$ writeIORef position (Just entry.ref, later)
                (handled, []) -> do
                    new <- Kushim.transact source do
                        new <- Kushim.query (Kushim.oldest 100 (foldMap Kushim.since handled <> condition))
                        if null new then Kushim.retry else pure new
                    writeIORef position (handled, new) >> next
    consume Stream{next}

-- | The marks whose line the event is on, those first that it is the last of.
marksOf :: Ref -> Transaction RO [Mark]
marksOf ref = do
    ends <- sortOn (\(_, end) -> end /= ref) . Map.toList <$> Kushim.marks
    map fst <$> filterM (\(_, end) -> Kushim.at end >> not . null <$> Kushim.query (ofRef ref)) ends

-- | The channel that what was said is in, or for what is on no mark, the one that it is said off.
channelOf :: Entry -> Transaction RO (Maybe Mark)
channelOf entry =
    marksOf entry.ref >>= \case
        mark : _ -> pure (Just mark)
        [] -> maybe (pure Nothing) (\parent -> Kushim.get parent >>= channelOf) entry.parent

-- | The message that it answers, if it comes right after that.
saidOff :: Entry -> Maybe Ref
saidOff entry = entry.parent <* guard (linked "answers" entry == entry.parent)

-- | The messages, each said in its channel, as the agent hears them, and what comes along with them.
hearing :: Served -> [(Maybe Mark, Entry)] -> Transaction RO ([Entry], ([Entry], [Event]))
hearing served said' = do
    messages <- traverse (\(place, one) -> (\found text -> Entry{ref = one.ref, parent = one.parent, event = heard (foldMap (address served) place) (listToMaybe found) one text}) <$> foldMap (Kushim.query . ofRef) (linked "answers" one) <*> pointed one.event.text) said'
    (messages,) <$> foldMap (carried . (.event.text)) messages

-- | What was said, as the agent that hears it has it, given what it answers and the text as 'pointed' has it. @.name@ is what the event is called on the ledger that it is from, and @.answers@ the one there that it answers.
heard :: Text -> Maybe Entry -> Entry -> Text -> Event
heard place answers entry =
    newEvent
        "heard"
        ( [("in", place), (".name", written entry.ref)]
            <> [("by", by) | Just by <- [known "by" entry]]
            <> [(".answers", written it) | Just it <- [linked "answers" entry]]
            <> [("answers", Haskcord.quote (textOf it)) | Just it <- [answers]]
            <> foldMap timed (timeOf entry)
        )

-- | Puts what was 'carried' into this ledger.
bring :: ([Entry], [Event]) -> Transaction RW ()
bring (files, seen) = traverse_ Kushim.include files >> traverse_ (Kushim.append Nothing) seen

-- | Whether the message has the name after an @\@@. A hyphen in it can be a space, so that @Opus-5@ is called by @\@Opus 5@ too.
mentions :: Text -> Entry -> Bool
mentions name entry = or [not (Text.any isAlphaNum (Text.take 1 after)) | (_, called) <- Text.breakOnAll ("@" <> plain name) (plain entry.event.text), let after = Text.drop (Text.length name + 1) called]
  where
    plain = Text.replace "-" " " . Text.toCaseFold

-- | Whether the message has a name after an @\@@.
namesSomebody :: Entry -> Bool
namesSomebody entry = or [not (Text.any isAlphaNum (Text.takeEnd 1 before)) && Text.any isAlphaNum (Text.take 1 (Text.drop 1 after)) | (before, after) <- Text.breakOnAll "@" entry.event.text]

-- | Whether the message was heard in the channel, as for one between two, where each is for the other: @wakeWhen (isIn (ledgerOf "alice-nammu") "main")@.
isIn :: Served -> Mark -> Entry -> Bool
isIn served channel entry = known "in" entry == Just (address served channel)

-- | Has the agent act at once on each message that calls it, but for one that begins with a dot.
wakeWhen :: (Entry -> Bool) -> Mark -> Agent
wakeWhen calls = Agent.wakeWhen "heard" (\entry -> calls entry && not (isDeferred entry.event.text))

-- | Has the agent act on a message right after its own words, in a channel or a fork from it, that is to nobody else.
wakeOnNext :: Mark -> Agent
wakeOnNext = Listening.wakeOnNext "heard"

-- | Says the text, which is Markdown, in the channel, as the agent on the branch. The files that it shows are in the agent's ledger. A name after an @\@@ addresses its owner.
say :: Ledger -> Mark -> Served -> Mark -> Text -> IO ()
say ledger own served channel text = now >>= \at -> open served \shared -> void $ post shared ledger (said own Nothing at text) (Kushim.extend channel)

-- | 'say', in answer to the message, where it was heard.
reply :: Ledger -> Mark -> Message -> Text -> IO ()
reply ledger own message text = now >>= \at -> open message.served \shared -> void $ post shared ledger (said own (Just message.ref) at text) (Kushim.extend message.channel)

-- | Says something short right off the message, such as an emoji, and not at the end of the channel. No mark moves. Who said the message hears it, however old that is.
react :: Ledger -> Mark -> Message -> Text -> IO ()
react ledger own message text = now >>= \at -> open message.served \shared -> void (post shared ledger (said own (Just message.ref) at text) (Kushim.append (Just message.ref)))

-- | 'react' with a mark: begins another channel on the same ledger. All until the message is in both.
forkAfter :: Ledger -> Mark -> Message -> Mark -> Text -> IO ()
forkAfter ledger own message new text =
    now >>= \at -> open message.served \shared -> do
        taken <- post shared ledger (said own (Just message.ref) at text) \event -> do
            taken <- isJust <$> Kushim.lookup new
            taken <$ unless taken (Kushim.append (Just message.ref) event >>= Kushim.mark new)
        when taken (ioError (userError ("there is a channel " <> show new.name <> " already")))

-- | The newest message that the agent heard with these words in it, or the one of this name.
find :: Ledger -> Mark -> Text -> IO (Maybe Message)
find ledger own name = do
    entries <- reverse <$> onBranch ledger own (Kushim.query (ofKind "heard"))
    pure (listToMaybe (mapMaybe messageIn (filter ((== name) . word . (.ref)) entries <> filter (has name . (.event.text)) entries)))
  where
    messageIn entry = do
        (host, channel) <- Text.breakOn "/" <$> known "in" entry
        Message (ledgerOf host) . Mark <$> Text.stripPrefix "/" channel <*> linked ".name" entry

-- | The message whose ref begins so, or the newest with these words in it by somebody else, whether the agent heard it or not, on the ledgers that it listens to, or that who it is a fork of does.
findMissed :: Ledger -> Mark -> Text -> IO (Maybe Message)
findMissed ledger own words' = do
    originals <- mapMaybe (known "original") <$> onBranch ledger own (Kushim.query (ofKind ".began"))
    marks <- Kushim.transact ledger Kushim.marks
    listToMaybe . concat <$> traverse there (nubOrd [ledgerOf name | mark <- Map.keys marks, listener <- own.name : originals, Just name <- [Text.stripPrefix (hears (Mark listener) "").name mark.name]])
  where
    there served = open served \shared -> Kushim.transact shared do
        named <- if Text.length words' >= 8 && Text.all isHexDigit words' then Kushim.query (Kushim.newest 1 (ofKind "said" <> Where "ref GLOB ?" [SQLText (words' <> "*")])) else pure []
        found <- filter (\entry -> known "by" entry /= Just own.name && has words' (textOf entry)) <$> Kushim.query (Kushim.newest 100 (ofKind "said" <> mayHave words'))
        concat <$> traverse (\entry -> map (\channel -> Message served channel entry.ref) . toList <$> channelOf entry) (take 1 (named <> reverse found))

-- | How far the agent has come on the ledger of the name.
hears :: Mark -> Text -> Mark
hears branch name = readerMark branch ("hears/" <> name)

-- | The newest fifty messages of the channel that the agent wasn't shown and that came after those that this gave it before, oldest first. The files in them are in its ledger then.
unread :: Ledger -> Mark -> Served -> Mark -> IO [Entry]
unread ledger own served channel = do
    shown <- Set.fromList . mapMaybe (linked ".name") <$> onBranch ledger own (Kushim.query (ofKind "heard"))
    new <- sinceRead ledger own place
    (messages, along) <- open served \shared -> do
        end <- Kushim.transact shared (Kushim.lookup channel) >>= maybe (ioError (userError ("there is no channel " <> show channel.name))) pure
        found <- Kushim.transact shared (Kushim.at end >> newestFifty (new <> ofKind "said") (\entry -> known "by" entry /= Just own.name && entry.ref `Set.notMember` shown))
        Kushim.transact shared (hearing served (map (Just channel,) found))
    Kushim.transact ledger (bring along)
    viewed ledger (map (.event.text) messages)
    for_ (nonEmpty messages) (hasRead ledger own place)
    pure messages
  where
    place = placeOf served channel

-- | The conversation that the message is part of, oldest first. The files in it are in the agent's ledger then.
around :: Ledger -> Mark -> Message -> IO [Entry]
around ledger own Message{served, channel, ref} = do
    (messages, along) <- open served \shared -> onBranch shared channel do
        before <- Kushim.query (Kushim.newest 60 (Kushim.upTo ref <> ofKind "said"))
        after <- Kushim.query (Kushim.oldest 60 (Kushim.since ref <> ofKind "said"))
        hearing served (map (Just channel,) (stretch before after))
    Kushim.transact ledger (bring along)
    viewed ledger (map (.event.text) messages)
    hasOpened ledger own messages
    pure messages

-- | The channels of the ledger, for 'Merkavah.Feed.writeFeed'.
channels :: Served -> Source.Source
channels served = Source.Source{name = served.name, opened = \_ _ -> open served, channels = \_ -> Map.fromList . map channel . filter (not . Text.elem '/' . (.name)) . Map.keys <$> Kushim.marks}
  where
    channel mark = (mark.name, Source.Channel{branch = mark, own = ofKind "said", shownAs})
    shownAs entry = do
        answers <- foldMap (Kushim.query . ofRef) (linked "answers" entry)
        let event = heard "" (listToMaybe answers) entry (textOf entry)
        pure event{header = Map.insert "name" (Text.take 8 (Text.drop 4 (written entry.ref))) (Map.delete "in" event.header)}

-- | Where 'Merkavah.Feed.feed' finds folds.
talk :: Served -> Maybe Served
talk = Just

said :: Mark -> Maybe Ref -> Moment -> Text -> Event
said own answers at = newEvent "said" ([("by", own.name)] <> [("answers", written it) | Just it <- [answers]] <> timed at)

-- | Puts the event where the transaction does on the ledger that is open, the first, with what it shows, from the agent's own. If a ref in it is on neither, or a mark not on the first, it throws, and nothing is said.
post :: Ledger -> Ledger -> Event -> (Event -> Transaction RW a) -> IO a
post shared ledger event place = do
    (along, notOwn) <- Kushim.transact ledger ((,) <$> carried event.text <*> missing event.text)
    posted <- Kushim.transact shared do
        lost <- filter (\target -> "mark:" `Text.isPrefixOf` target || target `elem` notOwn) <$> missing event.text
        if null lost then bring along >> Right <$> place event else pure (Left lost)
    either (ioError . userError . Text.unpack . nowhere) pure posted
