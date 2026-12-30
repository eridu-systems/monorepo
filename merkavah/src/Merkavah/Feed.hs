-- | A feed: an agent that wakes also hears of a few conversations that it wasn't in and would have wanted.
--
-- > nammu =
-- >     conversation …
-- >         <> unlessForked (feed [Discord.talk, Channel.talk board] (about ["barley", "goats"]))
--
-- `about` is a 'Choice', an ordinary function, and any other can stand in its place:
--
-- > \known conversations -> take 1 (about [] known (filter (any (has "goat" . (.text)) . (.messages)) conversations))
module Merkavah.Feed (
    feed,
    about,
    Choice,
    Known (..),
    Conversation (..),
    Message (..),
    Happenings (..),
    tellFeed,

    -- * Parts, for the tests
    Reader,
    reading,
    refresh,
) where

import Codec.Serialise (Serialise)
import Control.Monad (guard, join, unless, void)
import Data.Aeson (FromJSON, ToJSON, decodeStrictText)
import Data.Aeson.Text (encodeToLazyText)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, defaultTimeLocale, diffUTCTime, formatTime)
import GHC.Generics (Generic)
import Kushim (Entry (..), Ledger, Mark (..), Mode (RO), Ref, SQLData (..), Transaction, Where (..), ofKind, written)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event (linked, newEvent, timeOf, timed)
import Merkavah.Feed.Choice
import Merkavah.Feed.Talk
import Merkavah.Listening (people, shownBy)
import Merkavah.Moment (Moment, instant, now, shown, sleep)

-- | What happened somewhere, oldest first, and what happens after that. It is read a piece at a time, and nothing means that there is no more yet.
newtype Happenings = Happenings (Ledger -> Mark -> IO ([Happening], Happenings))

-- | Keeps ready what the agent will be told of the conversations in the sources when it wakes. It hears of each at most once, after it is over, and at most every six hours of any.
feed :: [Happenings] -> Choice -> Mark -> Agent
feed sources choose branch = Agent \ledger -> go ledger (reading sources)
  where
    go ledger reader = now >>= \at -> refresh ledger branch choose at reader >>= \later -> sleep pause >> go ledger later

interval :: NominalDiffTime
interval = 6 * 3600

-- | How far the sources are read, and what was heard there.
data Reader = Reader {sources :: [Happenings], talk :: Talk}

reading :: [Happenings] -> Reader
reading sources = Reader{sources, talk = silence}

-- | A line of a feed, and the names of the messages that it is about.
data Offer = Offer {line :: Text, messages :: [Text]}
    deriving (Eq, Generic, FromJSON, ToJSON, Serialise)

-- | Reads what is new, and keeps what the agent is to be told of it at the time.
refresh :: Ledger -> Mark -> Choice -> Moment -> Reader -> IO Reader
refresh ledger branch choose at reader = do
    (before, toldAt) <- lastTime
    later <- catchUp before reader
    unless (instant at `diffUTCTime` instant toldAt < interval) do
        let (past, new) = heard (instant before) (instant at) later.talk
            knowing = Known{name = branch.name, own = later.talk.own, everyone = later.talk.everyone, past}
        isShown <- flip Set.member <$> onBranch ledger branch (shownBy (saidSince (map start new)))
        let offers = map (offerOf knowing) (choose knowing (filter (not . any (\message -> message.isOwn || isShown message.name) . (.messages)) new))
        pending <- onBranch ledger offered (Kushim.query (Kushim.newest 1 mempty))
        unless (map offersIn pending == [offers]) (void (offer offers))
    pure later
  where
    offered = offeredMark branch
    offer offers = Kushim.transact ledger (Kushim.extend offered (newEvent ".offers" (timed at) (Lazy.toStrict (encodeToLazyText offers))))
    -- up to when conversations were chosen from, and when the agent was told
    lastTime = do
        told <- listToMaybe <$> onBranch ledger branch (Kushim.query (Kushim.newest 1 (ofKind "feed")))
        from <- traverse (Kushim.transact ledger . Kushim.get) (told >>= linked ".offers")
        begun <- listToMaybe <$> onBranch ledger offered (Kushim.query (Kushim.oldest 1 mempty))
        case (from >>= timeOf, told >>= timeOf, begun >>= timeOf) of
            (Just before, Just toldAt, _) -> pure (before, toldAt)
            (_, _, Just beginning') -> pure (beginning', beginning')
            _ -> (at, at) <$ offer []
    catchUp before Reader{sources, talk} = do
        (happenings, sources') <- unzip <$> traverse (\(Happenings continue) -> continue ledger branch) sources
        let later = Reader{sources = sources', talk = forget (instant before) (foldl' hear talk (concat happenings))}
        if all null happenings then pure later else catchUp before later
    start conversation = instant (NonEmpty.head conversation.messages).at

offersIn :: Entry -> [Offer]
offersIn entry = fromMaybe [] (decodeStrictText entry.event.text)

offeredMark :: Mark -> Mark
offeredMark branch = readerMark branch "feed"

-- | What has the day before the earliest of the times or a later one: elsewhere the clocks may show another.
saidSince :: [UTCTime] -> Where
saidSince = \case
    [] -> Where "FALSE" []
    times -> Where "header ->> '$.date' >= ?" [SQLText (Text.pack (formatTime defaultTimeLocale "%Y-%m-%d" (addUTCTime (-24 * 3600) (minimum times))))]

offerOf :: Known -> Conversation -> Offer
offerOf knowing conversation = Offer{line = Text.unwords (Text.words line), messages = NonEmpty.toList ((.name) <$> conversation.messages)}
  where
    first = NonEmpty.head conversation.messages
    count = NonEmpty.length conversation.messages
    line = people (NonEmpty.nub ((.by) <$> conversation.messages)) <> " in " <> first.place <> ", " <> shown first.at <> ", " <> Text.show count <> (if count == 1 then " message" else " messages") <> ": \"" <> gist knowing conversation <> "\""

-- | Tells the agent on the branch that ends at the event what its 'feed' has ready, but for what it was shown since. It says whether there was anything.
tellFeed :: Ledger -> Mark -> Ref -> IO Bool
tellFeed ledger branch end = do
    at <- now
    found <- onBranch ledger (offeredMark branch) (Kushim.query (Kushim.newest 1 mempty)) >>= traverse (Kushim.transact ledger . waiting) . listToMaybe
    case join found of
        Nothing -> pure False
        Just (from, offers) -> appendAfter ledger branch end (void (Kushim.extend branch (newEvent "feed" ((".offers", written from) : timed at) (Text.unlines (map (.line) offers)))))
  where
    waiting :: Entry -> Transaction RO (Maybe (Ref, [Offer]))
    waiting pending = do
        Kushim.at end
        told <- Kushim.query (Kushim.newest 1 (ofKind "feed"))
        since <- shownBy (Kushim.since pending.ref)
        let offers = filter (not . any (`Set.member` since) . (.messages)) (offersIn pending)
        pure ((pending.ref, offers) <$ guard (map (linked ".offers") told /= [Just pending.ref] && not (null offers)))
