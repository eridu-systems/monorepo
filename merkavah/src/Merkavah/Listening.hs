-- | What an agent hears of a conversation, wherever that is: what calls it, with what was said shortly before, and what is said shortly after that or after its own words.
module Merkavah.Listening (About (..), passedOn, asNext, wakeOnNext, deaf, missed, tellUnread, unreadIn, newestFifty, stretch, sinceRead, hasRead, hasOpened, shownBy) where

import Control.Monad (forever, guard, unless, void, when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Ref, Transaction, Where, ofKind)
import Kushim qualified
import Merkavah.Agent (Agent (..), appendAfter, awaitOn, onBranch, readerMark)
import Merkavah.Event (known, linked, newEvent, ofKinds, timeOf, timed, woken)
import Merkavah.Moment (Moment, instant, shown)
import Merkavah.Moment qualified as Moment
import Merkavah.Word (isDeferred, isNamedIn)

-- | What there is to know of something that happened to a message: @isSaid@ if it is the message itself.
data About message = About {message :: message, at :: UTCTime, isSaid, isOwn, calls :: Bool}

-- | What the agent gets when something happens in a conversation, itself and what it hasn't seen from before, oldest first. The past is what happened there for at least twice as long as the window: some of the first half tells what of the second the agent has seen already.
passedOn :: (Eq message) => NominalDiffTime -> (event -> About message) -> [event] -> event -> [event]
passedOn window about past this
    | listensAt now = [this]
    | startsListening now = unseen <> [this]
    | otherwise = [this | not now.isSaid]
  where
    now = about this
    before = map about past
    startsListening one = one.isSaid && (one.isOwn || one.calls)
    listensAt one = or [isWithin earlier one | earlier <- takeWhile ((/= one.message) . (.message)) before, startsListening earlier]
    unseen = [event | event <- past, let one = about event, one.isSaid && isUnseen one || one.message `elem` [message.message | message <- before, message.isSaid, isUnseen message]]
    isUnseen message = isWithin message now && not (listensAt message)
    isWithin earlier later = later.at `diffUTCTime` earlier.at < window

-- | The message, as the next one after the agent's own words.
asNext :: Event -> Event
asNext message = message{header = Map.insert ".next" "yes" message.header}

-- | Has the agent act on a message of the kind that is 'asNext', unless it begins with a dot or a turn reads it anyway.
wakeOnNext :: Text -> Mark -> Agent
wakeOnNext kind branch = Agent \ledger -> forever do
    (end, message) <- awaitOn ledger branch do
        turn <- Kushim.query (Kushim.newest 1 (ofKinds [".request", ".woken"]))
        unread <- Kushim.query (foldMap (Kushim.since . (.ref)) turn <> ofKind kind <> Kushim.field ".next" "yes")
        -- the request that follows a wake reads them
        pure (guard (map (.event.kind) turn /= [".woken"]) >> find (not . isDeferred . (.event.text)) (reverse unread))
    void (appendAfter ledger branch end (Kushim.extend branch (uncalled message) >>= void . Kushim.extend branch . woken))
  where
    uncalled message = newEvent "uncalled" [("in", place) | Just place <- [known "in" message]] "Nobody called you, you only spoke last. Usually say nothing; speak if the room would miss it. A reaction, or a message that begins with a dot, wakes nobody."

-- | Tells the agent on the branch, and wakes it, that nothing from this place reaches it, and why. It is told once, until events that meet the condition show that it heard something from there again: an agent that hears nothing can't know that by itself.
deaf :: Ledger -> Mark -> Text -> Where -> Text -> IO ()
deaf ledger branch place isHeard why = do
    told <- onBranch ledger branch do
        earlier <- find ((== Just place) . known "from") . reverse <$> Kushim.query (Kushim.newest 20 (ofKind "deaf"))
        case earlier of
            Just entry | entry.event.text == why -> (\heard -> [entry | null heard]) <$> Kushim.query (Kushim.newest 1 (Kushim.since entry.ref <> isHeard))
            _ -> pure []
    at <- Moment.now
    when (null told) (void (Kushim.transact ledger (Kushim.extend branch (newEvent "deaf" (("from", place) : timed at) why) >>= Kushim.extend branch . woken)))

-- | Keeps beside the agent's branch that a message came by in the place without being shown to it, given the event that it would have been shown.
missed :: Mark -> Text -> Event -> Transaction RW ()
missed branch place message = void (Kushim.extend (missedMark branch) (newEvent ".missed" (Map.toList about <> [("place", place)] <> [("named", "yes") | branch.name `isNamedIn` message.text]) ""))
  where
    about = Map.restrictKeys message.header (Set.fromList ("by" : "date" : "at" : ".sec" : ".zone" : identity))

missedMark :: Mark -> Mark
missedMark branch = readerMark branch "missed"

-- | The fields that say which message an event is about, on Discord and on a ledger.
identity :: [Text]
identity = [".message", ".name"]

-- | Tells the agent on the branch that ends at the event, if something woke it since its last request, what it has 'missed' since it was last told and neither was shown nor read later. It wakes nobody. It says whether there was anything.
tellUnread :: Ledger -> Mark -> Ref -> IO Bool
tellUnread ledger branch end = do
    at <- Moment.now
    found <- Kushim.transact ledger do
        Kushim.at end
        newest <- Kushim.query (Kushim.newest 1 (ofKinds [".woken", ".request", "unread"]))
        told <- Kushim.lookup toldMark
        latest <- Kushim.lookup (missedMark branch)
        case latest <* guard (map (.event.kind) newest == [".woken"] && latest /= told) of
            Nothing -> pure Nothing
            Just until' -> do
                Kushim.at until'
                new <- Kushim.query (foldMap Kushim.since told <> ofKind ".missed")
                Kushim.at end
                later <- foldMap (shownBy . Kushim.since . (.ref)) (listToMaybe new)
                lastReads <- foldMap (Kushim.query . lastRead) (nubOrd (mapMaybe (known "place") new))
                pure (Just (until', filter (not . any (`Set.member` later) . namesIn) (foldr after new lastReads)))
    case found of
        Nothing -> pure False
        Just (until', unread) -> do
            isTold <- appendAfter ledger branch end do
                unless (null unread) (void (Kushim.extend branch (newEvent "unread" [] (unreadIn at unread))))
                Kushim.mark toldMark until'
            pure (isTold && not (null unread))
  where
    toldMark = readerMark (missedMark branch) "told"
    about entry = map (`known` entry) identity
    after one entries = case break ((== about one) . about) entries of
        (before, _ : rest) -> filter ((/= known "place" one) . known "place") before <> rest
        _ -> entries

-- | A line for each place, those first where the agent was named, and then the newest.
unreadIn :: Moment -> [Entry] -> Text
unreadIn now unread = Text.intercalate "\n" (map line (take 8 places) <> ["and " <> several more "more place" | more > 0])
  where
    more = length places - 8
    places = map snd (sortOn (\(newest, messages) -> Down (any isNaming messages, newest)) (Map.elems byPlace))
    byPlace = Map.fromListWith (\(newest, later) (_, before) -> (newest, before <> later)) [(known "place" entry, (index, entry :| [])) | (index, entry) <- zip [0 :: Int ..] unread]
    isNaming = isJust . known "named"
    line messages =
        let first = NonEmpty.head messages
            named = length (NonEmpty.filter isNaming messages)
         in -- a name can have line breaks in it
            Text.unwords . Text.words $
                fromMaybe "" (known "place" first)
                    <> ": "
                    <> Text.show (length messages)
                    <> foldMap ((" since " <>) . clock) (timeOf first)
                    <> foldMap ((", by " <>) . people) (NonEmpty.nonEmpty (nubOrd (mapMaybe (known "by") (NonEmpty.toList messages))))
                    <> (if named > 0 then ", " <> Text.show named <> " with your name in them" else "")
    clock time = if day time == day now then Text.drop 11 (shown time) else shown time
    day = Text.take 10 . shown
    several count what = Text.show count <> " " <> what <> (if count == 1 then "" else "s")

-- | Of the messages up to one and those after it, both oldest first, the conversation around it: at most sixty each way, up to a silence of five minutes.
stretch :: [Entry] -> [Entry] -> [Entry]
stretch before after = reverse back <> drop 1 (untilPause (take 1 back <> after))
  where
    back = untilPause (reverse before)
    untilPause entries = take 60 (map fst (takeWhile (\(entry, neighbour) -> maybe True (isNear entry) neighbour) (zip entries (Nothing : map Just entries))))
    isNear one other = maybe True ((< 5 * 60) . abs) (diffUTCTime <$> (instant <$> timeOf one) <*> (instant <$> timeOf other))

-- | The names in a sentence, of more than three the first three.
people :: NonEmpty Text -> Text
people names
    | null others = one
    | length names <= 3 = Text.intercalate ", " (NonEmpty.init names) <> " and " <> NonEmpty.last names
    | otherwise = Text.intercalate ", " (NonEmpty.take 3 names) <> " and " <> Text.show (length names - 3) <> " more"
  where
    one :| others = names

-- | What came to the place after what the agent on the branch has read there. A fork has read what its original had.
sinceRead :: Ledger -> Mark -> Text -> IO Where
sinceRead ledger branch place = foldMap (foldMap Kushim.since . linked ".to") <$> onBranch ledger branch (Kushim.query (lastRead place))

lastRead :: Text -> Where
lastRead place = Kushim.newest 1 (ofKind ".read" <> Kushim.field "place" place)

-- | Keeps on the branch that the agent was given these messages, and has read the place up to the last of them, which may be on another ledger.
hasRead :: Ledger -> Mark -> Text -> NonEmpty Entry -> IO ()
hasRead ledger branch place messages = gaveMessages ledger branch ".read" ([("place", place), (".to", Kushim.written message.ref)] <> Map.toList (Map.restrictKeys message.event.header (Set.fromList identity))) (NonEmpty.toList messages)
  where
    message = NonEmpty.last messages

-- | Keeps on the branch that the agent was given these messages.
hasOpened :: Ledger -> Mark -> [Entry] -> IO ()
hasOpened ledger branch = gaveMessages ledger branch ".opened" []

gaveMessages :: Ledger -> Mark -> Text -> [(Text, Text)] -> [Entry] -> IO ()
gaveMessages ledger branch kind fields messages = do
    at <- Moment.now
    void (Kushim.transact ledger (Kushim.extend branch (newEvent kind (fields <> [(".messages", Text.unwords (concatMap namesIn messages))] <> timed at) "")))

-- | The names of the messages that the event is about.
namesIn :: Entry -> [Text]
namesIn entry = mapMaybe (`known` entry) identity <> foldMap Text.words (known ".messages" entry)

-- | The names of the messages that the agent was shown, or gave itself to read, by the events that meet the condition.
shownBy :: Where -> Transaction RO (Set Text)
shownBy condition = foldMap (\kind -> Set.fromList . concatMap namesIn <$> Kushim.query (condition <> ofKind kind)) ["discord", "heard", ".read", ".opened"]

-- | The newest fifty events that meet the condition and pass the test, oldest first.
newestFifty :: Where -> (Entry -> Bool) -> Transaction RO [Entry]
newestFifty condition test = go 50 Nothing
  where
    go left before = do
        page <- filter ((/= before) . Just . (.ref)) <$> Kushim.query (Kushim.newest 200 (foldMap Kushim.upTo before <> condition))
        let found = filter test page
        case page of
            oldest : _ | length found < left -> (<> found) <$> go (left - length found) (Just oldest.ref)
            _ -> pure (drop (length found - left) found)
