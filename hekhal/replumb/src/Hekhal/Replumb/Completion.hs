-- | How a statement that is typed can go on: the first way is put in the text and the others are listed by it, to go through.
module Hekhal.Replumb.Completion (
    Completion,
    asking,
    offered,
    next,
    considered,
    about,
    text,
    ways,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Hekhal.Widget
import Replumb.Wire (Candidate (..), Completions (..), Description (..))

-- | What was before the cursor and what after it, the ways to go on once they are known, the number of the one that is in the text, and what is known of it, or until that is there of the one before it.
data Completion = Completion {before, after :: Text, found :: Completions, current :: Int, about :: Maybe Description}
    deriving (Eq, Generic, ToJSON, FromJSON)

-- | None is known yet.
asking :: Text -> Text -> Completion
asking before after = Completion{before, after, found = Completions{replacing = 0, candidates = []}, current = 0, about = Nothing}

-- | With the ways to go on with what was asked for.
offered :: Text -> Completions -> Completion -> Maybe Completion
offered before found completion
    | completion.before == before, null completion.found.candidates, not (null found.candidates) = Just completion{found}
    | otherwise = Nothing

-- | The way so many after this one, round and round, if the cursor is after this one and there are others.
next :: Int -> Text -> Completion -> Maybe Completion
next step typed completion
    | count > 1, typed == start completion <> maybe "" (.replacement) (considered completion) = Just completion{current = (completion.current + step) `mod` count}
    | otherwise = Nothing
  where
    count = length completion.found.candidates

-- | With what is known of the way that is in the text.
about :: Maybe Description -> Completion -> Completion
about known completion = completion{about = known}

considered :: Completion -> Maybe Candidate
considered completion = listToMaybe (drop completion.current completion.found.candidates)

start :: Completion -> Text
start completion = Text.dropEnd completion.found.replacing completion.before

-- | All of the text, with the way in it.
text :: Completion -> Text
text completion = maybe completion.before ((start completion <>) . (.replacement)) (considered completion) <> completion.after

newtype Way = Way Text
    deriving (Eq)

instance Widget Way where
    shown (Way label) = Some (Code (Words label))

-- | The list that floats by the text, and what is known of the way that is in it.
ways :: Place Text -> Completion -> [Some]
ways at completion
    | length completion.found.candidates > 1
    , now at == text completion
    , Just way <- considered completion =
        let from = Text.length (start completion)
            range = (from, from + Text.length way.replacement)
            known description = markdown ("```haskell\n" <> way.label <> " :: " <> description.signature <> "\n```") : map (Some . Words) (maybeToList description.documentation)
         in Some (Near at range (Just completion.current) [Way candidate.label | candidate <- completion.found.candidates]) : [Some (Near at range Nothing (known description)) | Just description <- [completion.about]]
    | otherwise = []
