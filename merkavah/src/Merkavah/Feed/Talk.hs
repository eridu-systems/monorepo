-- | What is said in many places, cut into conversations, and how often each word is used.
module Merkavah.Feed.Talk (
    Message (..),
    Happening (..),
    Conversation (..),
    quietFrom,
    Uses (..),
    wordsIn,
    Talk (..),
    silence,
    hear,
    heard,
    forget,
    pause,
    stretch,
) where

import Data.Char (isAlpha, isAlphaNum)
import Data.List (partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Kushim (Entry)
import Merkavah.Event (timeOf)
import Merkavah.Moment (Moment, instant)

data Message = Message
    { name :: Text
    -- ^ Its number on Discord, or its ref in a channel.
    , place, by :: Text
    , isOwn :: Bool
    , isPrivate :: Bool
    -- ^ A direct message. It counts for the use of words, and is in no conversation.
    , at :: Moment
    , text :: Text
    , answers :: Maybe Text
    }
    deriving (Eq, Show)

-- | Something that happened to a message, which is given by its name.
data Happening = Said Message | Edited Text Text | Deleted Text | Reacted Text | Unreacted Text
    deriving (Eq, Show)

data Conversation = Conversation
    { messages :: NonEmpty Message
    , answered :: Int
    -- ^ By how many messages outside of it.
    , reactions :: Int
    }
    deriving (Eq, Show)

-- | When the conversation is over, if nothing more is said.
quietFrom :: Conversation -> UTCTime
quietFrom conversation = addUTCTime pause (instant (NonEmpty.last conversation.messages).at)

-- | The silence that ends a conversation.
pause :: NominalDiffTime
pause = 5 * 60

-- | The most messages of a conversation.
longest :: Int
longest = 60

-- | How many messages there are, and how many of them have each word.
data Uses = Uses {total :: Int, having :: Map Text Int}
    deriving (Eq, Show)

instance Semigroup Uses where
    one <> other = Uses (one.total + other.total) (Map.unionWith (+) one.having other.having)

instance Monoid Uses where
    mempty = Uses 0 Map.empty

-- | The words of a text, without their endings and the addresses of pages.
wordsIn :: Text -> Set Text
wordsIn text = Set.fromList [stem word | piece <- Text.words (Text.toCaseFold text), not ("://" `Text.isInfixOf` piece), word <- Text.split (not . isAlphaNum) piece, Text.length word > 2, Text.any isAlpha word]
  where
    stem word = case [short | ending <- ["ing", "ed", "es", "s"], Just short <- [Text.stripSuffix ending word], Text.length short > 2] of
        short : _ -> short
        [] -> word

-- | All that was heard.
data Talk = Talk
    { own, everyone :: Uses
    , conversations :: Map Text Conversation
    -- ^ By the name of the message that began each.
    , begunBy :: Map Text Text
    -- ^ That name for each message.
    , latest :: Map Text Text
    -- ^ That name for the newest conversation of each place.
    }

silence :: Talk
silence = Talk mempty mempty Map.empty Map.empty Map.empty

hear :: Talk -> Happening -> Talk
hear talk = \case
    Said message
        | message.isPrivate -> counted message
        | otherwise -> placed message (counted message)
    Edited name text -> within name \conversation -> Just conversation{messages = (\message -> if message.name == name then message{text} else message) <$> conversation.messages}
    Deleted name -> within name \conversation -> (\messages -> conversation{messages}) <$> NonEmpty.nonEmpty (NonEmpty.filter ((/= name) . (.name)) conversation.messages)
    Reacted name -> within name \conversation -> Just conversation{reactions = conversation.reactions + 1}
    Unreacted name -> within name \conversation -> Just conversation{reactions = conversation.reactions - 1}
  where
    within name change = talk{conversations = changing talk name change}
    changing now name change = maybe now.conversations (\key -> Map.update change key now.conversations) (Map.lookup name now.begunBy)
    counted message =
        let use = Uses 1 (Map.fromSet (const 1) (wordsIn message.text))
         in talk{own = if message.isOwn then use <> talk.own else talk.own, everyone = use <> talk.everyone}
    placed message now =
        let going = [(begun, before) | Just begun <- [Map.lookup message.place now.latest], Just before <- [Map.lookup begun now.conversations], goesOn before]
            (key, conversation) = case going of
                (begun, before) : _ -> (begun, before{messages = before.messages <> pure message})
                [] -> (message.name, Conversation{messages = pure message, answered = 0, reactions = 0})
            elsewhere = [name | Just name <- [message.answers], Map.lookup name now.begunBy /= Just key]
            answering = foldl' (\conversations' name -> changing now{conversations = conversations'} name \one -> Just one{answered = one.answered + 1}) now.conversations elsewhere
            goesOn before = NonEmpty.length before.messages < longest && instant message.at < quietFrom before
         in now{conversations = Map.insert key conversation answering, begunBy = Map.insert message.name key now.begunBy, latest = Map.insert message.place key now.latest}


-- | The conversations that were over by the time, newest first, and those that were over between it and the second time.
heard :: UTCTime -> UTCTime -> Talk -> ([Conversation], [Conversation])
heard before now talk = partition ((<= before) . quietFrom) (filter ((<= now) . quietFrom) (sortOn (Down . quietFrom) (Map.elems talk.conversations)))

-- | Drops the conversations that were over by the time, but for the newest two hundred.
forget :: UTCTime -> Talk -> Talk
forget before talk = talk{conversations, begunBy = Map.filter (`Map.member` conversations) talk.begunBy}
  where
    (over, going) = partition ((<= before) . quietFrom . snd) (Map.toList talk.conversations)
    conversations = Map.fromList (going <> take 200 (sortOn (Down . quietFrom . snd) over))

-- | Of the messages up to one and those after it, both oldest first, the conversation around it.
stretch :: [Entry] -> [Entry] -> [Entry]
stretch before after = reverse back <> drop 1 (untilPause (take 1 back <> after))
  where
    back = untilPause (reverse before)
    untilPause entries = take longest (map fst (takeWhileJoined (zip entries (Nothing : map Just entries))))
    takeWhileJoined = takeWhile \(entry, neighbour) -> maybe True (isNear entry) neighbour
    isNear one other = maybe True ((< pause) . abs) (diffUTCTime <$> (instant <$> timeOf one) <*> (instant <$> timeOf other))
