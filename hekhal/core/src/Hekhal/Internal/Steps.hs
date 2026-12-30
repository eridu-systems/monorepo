-- | A window's history, which is of its own and not of its pages: each thing that somebody does in it is a step, a move of the cursor or a letter too. Going back moves the window and never the world.
module Hekhal.Internal.Steps (
    Link,
    Sight (..),
    Cursor (..),
    Spot (..),
    Hop,
    isLike,
    Step (..),
    Steps (..),
    begun,
    stepped,
    backward,
    forward,
    Reach,
    toLast,
    toNext,
    untilBefore,
    untilAfter,
    beforePage,
    afterPage,

    -- * What is kept
    Act (..),
    Kept (..),
    Keeper (..),
    forgetful,
) where

import Data.Aeson (FromJSON, ToJSON, Value (String))
import Data.List (find, findIndex)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Hekhal.Internal.State (Edit (..), Path, View)

-- | A page's address, such as @agent:nammu@.
type Link = Text

-- | What a window shows: a page, the how many-th that it has been at, and the cursor in it and in each layer over it.
data Sight = Sight {page :: Link, stay :: Int, cursors :: [Maybe Cursor], listed :: Bool}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | What is selected, by the names of things and not by where they are, and what is at the top of each part that scrolls, unless that is at its end.
data Cursor = Cursor {from, to :: Spot, isTyping, isExtending :: Bool, scrolls :: [([Hop], Maybe Double)]}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | A thing, or a place between two characters of its text.
data Spot = Spot {thing :: [Hop], letter :: Maybe Int}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | A part of a thing: the one of a name, or else of a place among them all.
type Hop = Either Int Text

-- | Whether they differ in no more than how far things are scrolled.
isLike :: Sight -> Sight -> Bool
isLike one other = still one == still other
  where
    still sight = sight{cursors = map (fmap \cursor -> cursor{scrolls = []}) sight.cursors}

-- | What the window showed after it, and what it did to the states of pages. The window's own state is at no address.
data Step = Step {at :: UTCTime, sight :: Sight, edits :: [(Link, Edit)], asks :: [(Link, Path)]}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | The step that a window is at, and those before and after it, the nearest first.
data Steps = Steps {here :: Step, past, future :: [Step]}

begun :: Step -> Steps
begun here = Steps{here, past = [], future = []}

-- | With another step, after which the future is another. What it was is in the ledger.
stepped :: Step -> Steps -> Steps
stepped here now = Steps{here, past = now.here : now.past, future = []}

backward, forward :: Steps -> Maybe Steps
backward now = case now.past of
    here : past -> Just Steps{here, past, future = now.here : now.future}
    [] -> Nothing
forward now = case now.future of
    here : future -> Just Steps{here, past = now.here : now.past, future}
    [] -> Nothing

-- | How many steps something is away, if it is known.
type Reach = Steps -> Maybe Int

-- | The step before, and the one after.
toLast, toNext :: Reach
toLast now = 1 <$ listToMaybe now.past
toNext now = 1 <$ listToMaybe now.future

-- | To before the window last went to another page, and to after it next does.
beforePage, afterPage :: Reach
beforePage now = untilAway now now.past
afterPage now = untilAway now now.future

untilAway :: Steps -> [Step] -> Maybe Int
untilAway now steps = (+ 1) <$> findIndex ((/= now.here.sight.stay) . (.sight.stay)) steps

-- | To before a text was changed, and to after the next time that one was, all that was typed at once.
untilBefore, untilAfter :: Reach
untilBefore now = untilChanged (zip (map (.edits) (now.here : now.past)) (map (.sight) now.past))
untilAfter now = untilChanged [(step.edits, step.sight) | step <- now.future]

untilChanged :: [([(Link, Edit)], Sight)] -> Maybe Int
untilChanged moves = fst <$> find (not . isTyping . snd . snd) (dropWhile (not . any (isText . snd) . fst . snd) (zip [1 ..] moves))
  where
    isText edit = or [True | Just (String _) <- [edit.was, edit.is]]
    isTyping sight = or [cursor.isTyping | Just cursor <- sight.cursors]

-- | What is written down of a window: a step, that it went back by one, or on, that something came in the world of what was asked for on a page, by its name there, or that what is at a place of a page's state is to be kept.
data Act = Took Step | Back | On | Became Link Text | Keeping Link Path

-- | A window as it was left at a time, with what people had changed of its pages' states. A new one is as the last one was, until it goes to its first page.
data Kept = Kept {steps :: Steps, views :: Map Link View, since :: UTCTime, isNew :: Bool}

-- | Where a window's steps are kept.
data Keeper = Keeper
    { kept :: Maybe Kept
    , older :: IO [Step]
    -- ^ More of those before the ones that are known, the nearest first.
    , keep :: Bool -> [Act] -> Sight -> (Link -> Maybe (Path -> Maybe Value)) -> IO ()
    -- ^ In order, and then what the window shows by now, and what is at a path of the state of a page that it has been at. What the pages' worlds have changed since then too is kept if this is so.
    }

forgetful :: Keeper
forgetful = Keeper{kept = Nothing, older = pure [], keep = \_ _ _ _ -> pure ()}
