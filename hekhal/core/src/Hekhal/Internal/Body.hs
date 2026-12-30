-- | What hekhal looks into: every widget comes down to a body, which nobody who writes a page sees.
module Hekhal.Internal.Body (
    filled,
    isAround,
    outside,
    layers,
    near,
    Widget (..),
    Some (..),
    Body (..),
    Leaf (..),
    Way (..),
    Ties (..),
    Words (..),
    Language (..),
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay)
import Data.Typeable (Typeable, cast)
import Dub.Markdown (Markdown)
import Hekhal.Internal.Lanes (Lanes)
import Hekhal.Internal.Place (Change, Place, same)
import Hekhal.View (Span)

-- | A value that shows itself as others, down to what is built in. Two that are equal look the same, and it isn't asked again what it shows while it is as it was.
class (Eq value, Typeable value) => Widget value where
    shown :: value -> Some
    shown = Some

    -- | What can be done with it, by name. The keys for it are hekhal's.
    actions :: value -> Map Text Change
    actions _ = Map.empty

    -- | What tells it from the others of its type beside it, however it changes and wherever it goes: the cursor, a selection and the scroll stay with it. Without one it is told by its place and by what it is equal to.
    name :: value -> Maybe Text
    name _ = Nothing

    body :: value -> Body
    body value = Thing (Some value) (body (shown value))

    -- | Whether it is there for what can be done with it, which is seen wherever it stands.
    pressed :: value -> Bool
    pressed _ = False

    -- | Of the space that is divided.
    share :: value -> Int
    share _ = 1

    {-# MINIMAL shown | body #-}

data Some = forall value. (Widget value) => Some value

instance Eq Some where
    Some one == Some other = maybe False (same one) (cast other)

instance Widget Some where
    shown (Some value) = shown value
    actions (Some value) = actions value
    name (Some value) = name value
    pressed (Some value) = pressed value
    body (Some value) = body value
    share (Some value) = share value

-- | One under another, in whatever it stands.
instance (Widget value) => Widget [value] where
    body = Many (Under Nothing) . map body

instance Widget Words where
    body = Leaf . Said

data Body
    = Leaf Leaf
    | -- | Text to edit.
      Writing Language (Place Text)
    | -- | A value of a page's, and what it shows.
      Thing Some Body
    | Many Way [Body]
    | -- | Where the page that a window is at goes.
      Hole

-- | What equal things show isn't looked at.
instance Eq Body where
    one == other = case (one, other) of
        (Leaf leaf, Leaf leaf') -> leaf == leaf'
        (Writing language text, Writing language' text') -> language == language' && text == text'
        (Thing thing _, Thing thing' _) -> thing == thing'
        (Many way bodies, Many way' bodies') -> way == way' && bodies == bodies'
        (Hole, Hole) -> True
        _ -> False

-- | With a page where there is a hole for it, in what divides the window or is in layers.
filled :: Some -> Body -> Body
filled page whole = fromMaybe whole (go whole)
  where
    go = \case
        Hole -> Just (body page)
        -- with another page in it, it is another thing
        Thing around inner -> Thing (Some (Around around page)) <$> go inner
        Many way bodies | divides way, found <- map go bodies, any isJust found -> Just (Many way (zipWith fromMaybe bodies found))
        _ -> Nothing

-- | The things that the page is in, the innermost first.
outside :: Body -> [Some]
outside = fromMaybe [] . go
  where
    go = \case
        Hole -> Just []
        Thing thing inner -> (<> [thing]) <$> go inner
        Many way bodies | divides way -> listToMaybe (mapMaybe go bodies)
        _ -> Nothing

-- | The layers, from the lowest, each in the things that it is in.
layers :: Body -> [Body]
layers = \case
    Thing thing inner -> map (Thing thing) (layers inner)
    Many Over bodies -> concatMap layers bodies
    Many way bodies | divides way, found <- map layers bodies -> Many way [fromMaybe (Many (Under Nothing) []) (listToMaybe there) | there <- found] : concatMap (drop 1) found
    other -> [other]

-- | What it floats by, if that is a text.
near :: Body -> Maybe ([Text], (Int, Int), Maybe Int)
near = \case
    Thing _ inner -> near inner
    Many (By path range part) _ -> Just (path, range, part)
    _ -> Nothing

-- | Whether what is in it has a part of the window to itself, if it has.
divides :: Way -> Bool
divides = \case
    Sideways _ -> True
    Downwards _ -> True
    Over -> True
    _ -> False

-- | A thing of the window's, which has the page in it.
data Around = Around Some Some
    deriving (Eq)

isAround :: Some -> Bool
isAround (Some value) = isJust (cast @_ @Around value)

instance Widget Around where
    shown (Around thing _) = thing
    actions (Around thing _) = actions thing
    name (Around thing _) = name thing

data Leaf
    = Said Words
    | Prose Markdown
    | -- | What a program printed: its lines, or the rows of its screen.
      Print [[Span]]
    | -- | One under another, their colons are in line.
      Time TimeOfDay
    | -- | At the right of its space and cut to a line, as the names in a log are.
      Aside Words
    deriving (Eq)

-- | How several stand to each other.
data Way
    = -- | With these shares of the width.
      Sideways [Int]
    | -- | With these shares of the height, where there is one to divide.
      Downwards [Int]
    | -- | As words in a paragraph.
      Along
    | -- | One under another, for as long as it takes. A log is read from its end, and has ties.
      Under (Maybe Ties)
    | -- | Each over those before it.
      Over
    | -- | By these characters of the text at a path, with the glass on the part of a number, or else beside that of what it is over.
      By [Text] (Int, Int) (Maybe Int)
    deriving (Eq)

-- | Who answers whom in a log, by the names of its entries, and the logs beside it.
data Ties = Ties {answers :: Map Text Text, lanes :: Lanes}
    deriving (Eq)

-- | Text of a paragraph, whose lines end where it has a line break. A literal string is some. What is wet says that something goes on right now.
data Words = Words Text | Bold Words | Italic Words | Code Words | Quiet Words | Wet Words | Link Text Words | Together [Words]
    deriving (Eq, Show)

instance Semigroup Words where
    one <> other = Together [one, other]

instance Monoid Words where
    mempty = Together []

instance IsString Words where
    fromString = Words . Text.pack

-- | What people write in looks as what is read does, and Haskell as code. What is hidden is dots, to copy too, and in no step.
data Language = Natural | Haskell | Hidden
    deriving (Eq)
