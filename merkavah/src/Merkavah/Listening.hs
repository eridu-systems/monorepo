-- | What an agent hears of a conversation, wherever that is: what calls it, with what was said shortly before, and what is said shortly after that or after its own words.
module Merkavah.Listening (About (..), passedOn, deaf, missed, tellUnread, unreadIn, newestFifty, sinceRead, hasRead) where

import Control.Monad (guard, unless, void, when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Ref, Transaction, Where, ofKind)
import Kushim qualified
import Merkavah.Agent (appendAfter, onBranch, readerMark)
import Merkavah.Event (known, linked, newEvent, ofKinds, timeOf, timed, woken)
import Merkavah.Moment (Moment, shown)
import Merkavah.Moment qualified as Moment
import Merkavah.Word (isWordIn)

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
missed branch place message = void (Kushim.extend (missedMark branch) (newEvent ".missed" (Map.toList about <> [("place", place)] <> [("named", "yes") | spaced branch.name `isWordIn` spaced message.text]) ""))
  where
    about = Map.restrictKeys message.header (Set.fromList ("by" : "date" : "at" : ".sec" : ".zone" : identity))
    spaced = Text.replace "-" " "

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
                later <- Kushim.query (foldMap (Kushim.since . (.ref)) (listToMaybe new) <> ofKinds ["discord", "heard"])
                lastReads <- foldMap (Kushim.query . lastRead) (nubOrd (mapMaybe (known "place") new))
                pure (Just (until', filter ((`notElem` map about later) . about) (foldr after new lastReads)))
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
                    <> people (nubOrd (mapMaybe (known "by") (NonEmpty.toList messages)))
                    <> (if named > 0 then ", " <> Text.show named <> " with your name in them" else "")
    clock time = if day time == day now then Text.drop 11 (shown time) else shown time
    day = Text.take 10 . shown
    people = \case
        [] -> ""
        [one] -> ", by " <> one
        several' | length several' <= 3 -> ", by " <> Text.intercalate ", " (init several') <> " and " <> last several'
        several' -> ", by " <> Text.intercalate ", " (take 3 several') <> " and " <> Text.show (length several' - 3) <> " more"
    several count what = Text.show count <> " " <> what <> (if count == 1 then "" else "s")

-- | What came to the place after what the agent on the branch has read there. A fork has read what its original had.
sinceRead :: Ledger -> Mark -> Text -> IO Where
sinceRead ledger branch place = foldMap (foldMap Kushim.since . linked ".to") <$> onBranch ledger branch (Kushim.query (lastRead place))

lastRead :: Text -> Where
lastRead place = Kushim.newest 1 (ofKind ".read" <> Kushim.field "place" place)

-- | Keeps on the branch that the agent has read the place up to this message, which may be on another ledger.
hasRead :: Ledger -> Mark -> Text -> Entry -> IO ()
hasRead ledger branch place message = void (Kushim.transact ledger (Kushim.extend branch (newEvent ".read" ([("place", place), (".to", Kushim.written message.ref)] <> Map.toList (Map.restrictKeys message.event.header (Set.fromList identity))) "")))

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
