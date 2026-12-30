-- | A row of a log: who, when and what. Every log has them in the same shares of its width, and a name that is wider than its share is cut.
module Hekhal.LogRow (
    logRow,
    shortened,

    -- * What is unfolded
    Unfolded,
    Folding (..),
    folding,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Clock (Clock)
import Hekhal.Internal.Body (Body (..), Leaf (..), Widget (body), Words (..))
import Hekhal.Widget (Change, Place, Row (..), Share (..), Some (..), action, now, ($~))

logRow :: (Widget what) => Words -> Maybe Clock -> what -> Some
logRow who time what = Some (Row (Share 3 (Who who), Share 2 (maybe (Some (Who "")) Some time), Share 17 what))

newtype Who = Who Words
    deriving (Eq)

instance Widget Who where
    body (Who who) = Leaf (Aside (Bold who))

-- | As much of a name as a row in a narrow window has on one line: 12 letters, or the whole words in them.
shortened :: Text -> Text
shortened name
    | Text.length name <= 12 = name
    | (words', _) <- Text.breakOnEnd " " (Text.take 12 name), not (Text.null words') = Text.stripEnd words' <> "…"
    | otherwise = Text.take 11 name <> "…"

-- | What people have unfolded on a page, by its name. It is a field of its own in the page's state, beside what the world says, which can change without it.
newtype Unfolded = Unfolded (Map Text Bool)
    deriving newtype (Eq, Show, Semigroup, Monoid, ToJSON, FromJSON)

-- | Whether something is unfolded, and what folds and unfolds it.
data Folding = Folding {isOpen :: Bool, unfold :: Map Text Change}

instance Eq Folding where
    one == other = one.isOpen == other.isOpen

folding :: Place Unfolded -> Text -> Folding
folding unfolded name = Folding{isOpen = Map.member name (open (now unfolded)), unfold = action "unfold" [unfolded $~ Unfolded . Map.alter (maybe (Just True) (const Nothing)) name . open]}
  where
    open (Unfolded names) = names
