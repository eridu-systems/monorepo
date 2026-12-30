-- | Which conversations an agent would have wanted, by counting.
module Merkavah.Feed.Choice (Choice, Known (..), about, gist) where

import Data.List (sortOn)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum (..))
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Feed.Talk
import Merkavah.Word (isNamedIn)

-- | Picks those worth a line from the conversations since last time, best first.
type Choice = Known -> [Conversation] -> [Conversation]

data Known = Known
    { name :: Text
    -- ^ The agent's.
    , own, everyone :: Uses
    -- ^ The words that the agent uses, and that all do, itself included.
    , past :: [Conversation]
    -- ^ Earlier ones, to compare with.
    }

-- | The three best: those that name the agent, and then those of several people that score higher than nine in ten do. The words are what it likes to hear of, besides those that it uses itself.
about :: [Text] -> Choice
about liked known conversations = take 3 (best naming <> best (filter standsOut others))
  where
    (naming, others) = (filter isNaming conversations, filter (not . isNaming) conversations)
    isNaming = any (isNamedIn known.name . (.text)) . (.messages)
    best = sortOn (Down . score)
    score = getSum . (likeness (foldMap wordsIn liked) <> returnedTo <> reactedTo) known
    standsOut conversation = score conversation > 0 && length speakers > 1 && 10 * length (filter (>= score conversation) scores) <= length scores
      where
        speakers = Set.fromList (map (.by) (NonEmpty.toList conversation.messages))
    scores = map score (filter (not . any (.isOwn) . (.messages)) known.past <> others)

-- | How well a conversation fits an agent by one measure. They add up.
type Score = Known -> Conversation -> Sum Double

-- | Whether its words are rare ones that the agent uses more than others do, or that it likes.
likeness :: Set.Set Text -> Score
likeness liked known conversation = Sum (sum (map weight (Set.toList said)) / sqrt (fromIntegral (max 1 (Set.size said))))
  where
    said = foldMap (wordsIn . (.text)) conversation.messages
    weight word = (max 0 (log ((uses known.own word + 1) / (expected word + 1))) + (if word `Set.member` liked then 3 else 0)) * rarity known word
    expected word = uses known.everyone word * fromIntegral known.own.total / fromIntegral (max 1 known.everyone.total)

returnedTo, reactedTo :: Score
returnedTo _ conversation = Sum (log (1 + fromIntegral conversation.answered))
reactedTo _ conversation = Sum (log (1 + fromIntegral (max 0 conversation.reactions)) / 2)

uses :: Uses -> Text -> Double
uses counted word = fromIntegral (Map.findWithDefault 0 word counted.having)

rarity :: Known -> Text -> Double
rarity known word = log (fromIntegral (known.everyone.total + 1) / max 1 (uses known.everyone word))

-- | The sentence that has most of what the conversation is about, among those that name the agent if there are any.
gist :: Known -> Conversation -> Text
gist known conversation = case sortOn (Down . weight) (if null naming then sentences else naming) of
    sentence : _ -> cut sentence
    [] -> ""
  where
    sentences = foldMap (sentencesIn . (.text)) conversation.messages
    naming = filter (isNamedIn known.name) sentences
    counted = foldMap (Uses 1 . Map.fromSet (const 1) . wordsIn . (.text)) conversation.messages
    weight sentence =
        let said = wordsIn (cut sentence)
         in sum [uses counted word * rarity known word | word <- Set.toList said] / sqrt (fromIntegral (max 8 (Set.size said)))

sentencesIn :: Text -> [Text]
sentencesIn text = filter (Text.any (/= ' ')) (concatMap (go . Text.unwords . Text.words) (Text.lines text))
  where
    go line = case [Text.splitAt (Text.length before + 1) line | end <- [". ", "! ", "? "], (before, found) <- [Text.breakOn end line], not (Text.null found)] of
        [] -> [line]
        ends -> let (sentence, rest) = NonEmpty.head (NonEmpty.fromList (sortOn (Text.length . fst) ends)) in sentence : go (Text.stripStart rest)

-- | At most 200 characters, in whole words.
cut :: Text -> Text
cut sentence
    | Text.length sentence <= 200 = sentence
    | otherwise = let whole = Text.stripEnd (Text.dropWhileEnd (/= ' ') (Text.take 200 sentence)) in if Text.null whole then Text.take 200 sentence else whole
