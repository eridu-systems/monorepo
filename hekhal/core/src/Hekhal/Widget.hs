{-# LANGUAGE NoFieldSelectors #-}

-- | What a page is written with: values that show themselves as other values, down to those that are built in.
--
-- > data Task = Task {title :: Text, done :: Bool} deriving (Eq, Generic, ToJSON, FromJSON)
-- >
-- > instance Widget (Place Task) where
-- >     shown task = Some (Row (Share 1 (Checkbox task.done), Share 9 (Editable task.title)))
--
-- What can only be read is an instance of the value, and what can be changed one of its place.
module Hekhal.Widget (
    Widget (shown, actions, name),
    Some (..),
    action,

    -- * Places
    Place,
    now,
    ($=),
    ($~),
    each,
    Change,
    asked,
    keeping,
    byTyped,

    -- * Words
    Words (..),
    markdown,
    Printed (..),

    -- * What is changed
    Editable (..),
    Checkbox (..),
    Button (..),

    -- * How things stand to each other
    Row (..),
    Column (..),
    Share (..),
    Flow (..),
    List (..),
    Lanes,
    Branch (..),
    lanes,
    Stack (..),
    Near (..),
    Parts,
    Here (..),
) where

import Data.Function qualified as Function
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Typeable (Typeable)
import Dub.Markdown (Markdown (..))
import Hekhal.Internal.Body hiding (answers, lanes)
import Hekhal.Internal.Lanes (Branch (..), Lanes, lanes)
import Hekhal.Internal.Place
import Hekhal.View (Span)

-- | A name for changes, which are done one after the other.
action :: Text -> [Change] -> Map Text Change
action called changes = Map.singleton called (mconcat changes)

-- | Its paragraphs, lists, tables and code, one under another.
markdown :: Text -> Some
markdown = Some . Written . Markdown

newtype Written = Written Markdown
    deriving (Eq)

instance Widget Written where
    body (Written text) = Leaf (Prose text)

-- | What a program printed, with its colours: its lines, or the rows of its screen.
newtype Printed = Printed [[Span]]
    deriving (Eq)

instance Widget Printed where
    body (Printed rows) = Leaf (Print rows)

-- | Text to edit, or Haskell, which looks as code does, or a secret, which shows as dots. That is in no step, unless a change of a page's own is of it, or of all that it is in.
data Editable = Editable (Place Text) | Source (Place Text) | Secret (Place Text)
    deriving (Eq)

instance Widget Editable where
    body = \case
        Editable text -> Writing Natural text
        Source text -> Writing Haskell text
        Secret text -> Writing Hidden text

newtype Checkbox = Checkbox (Place Bool)
    deriving (Eq)

instance Widget Checkbox where
    shown (Checkbox on) = Some (Words (if now on then "☑" else "☐"))
    actions (Checkbox on) = action "toggle" [on $~ not]
    pressed _ = True

-- | By what it says, which is also the name of what it does.
data Button = Button Text [Change]

instance Eq Button where
    (==) = (==) `Function.on` \(Button label _) -> label

instance Widget Button where
    shown (Button label _) = Some (Words label)
    actions (Button label changes) = action label changes
    pressed _ = True

-- | So many shares of a row's width or a column's height, where others have one.
data Share value = Share Int value
    deriving (Eq)

instance (Widget value) => Widget (Share value) where
    body (Share _ value) = body value
    share (Share count _) = count

-- | What stands together: a list of one type, or a tuple of several.
class (Eq parts, Typeable parts) => Parts parts where
    several :: parts -> [(Int, Body)]

one :: (Widget value) => value -> (Int, Body)
one value = (share value, body value)

instance (Widget value) => Parts [value] where
    several = map one

instance (Widget a, Widget b) => Parts (a, b) where
    several (a, b) = [one a, one b]

instance (Widget a, Widget b, Widget c) => Parts (a, b, c) where
    several (a, b, c) = [one a, one b, one c]

instance (Widget a, Widget b, Widget c, Widget d) => Parts (a, b, c, d) where
    several (a, b, c, d) = [one a, one b, one c, one d]

instance (Widget a, Widget b, Widget c, Widget d, Widget e) => Parts (a, b, c, d, e) where
    several (a, b, c, d, e) = [one a, one b, one c, one d, one e]

divided :: (Parts parts) => ([Int] -> Way) -> parts -> Body
divided way parts = let (shares, bodies) = unzip (several parts) in Many (way shares) bodies

together :: (Parts parts) => Way -> parts -> Body
together way = Many way . map snd . several

-- | Side by side, over the whole width.
newtype Row parts = Row parts
    deriving (Eq)

instance (Parts parts) => Widget (Row parts) where
    body (Row parts) = divided Sideways parts

-- | One under another, over the whole height. In a list, which has none to divide, each is as high as it needs.
newtype Column parts = Column parts
    deriving (Eq)

instance (Parts parts) => Widget (Column parts) where
    body (Column parts) = divided Downwards parts

-- | Words and things with a space between them, as a paragraph.
newtype Flow parts = Flow parts
    deriving (Eq)

instance (Parts parts) => Widget (Flow parts) where
    body (Flow parts) = together Along parts

-- | One under another, scrolled. A log is read from its end, where it stays as it grows, and has a line from the name of each that answers an earlier one, by their names, to that. The branches of one that forks are beside it, where there is room for them, and "left" and "right" go to them.
data List parts = List parts | Log {answers :: Map Text Text, lanes :: Lanes, parts :: parts}
    deriving (Eq)

instance (Parts parts) => Widget (List parts) where
    body = \case
        List parts -> together (Under Nothing) parts
        Log answers beside parts -> together (Under (Just (Ties answers beside))) parts

-- | The page that a window is at, in what the window shows: by itself, or in a stack, a row or a column.
data Here = Here
    deriving (Eq)

instance Widget Here where
    body Here = Hole

-- | Each over those before it.
newtype Stack parts = Stack parts
    deriving (Eq)

instance (Parts parts) => Widget (Stack parts) where
    body (Stack parts) = together Over parts

-- | In a stack, what floats by these characters of a text for as long as the cursor is right after them and types there, as the ways to go on with them do. The glass is on the part of a number, or without one it stands beside that of the one before it in the stack.
data Near parts = Near (Place Text) (Int, Int) (Maybe Int) parts
    deriving (Eq)

instance (Parts parts) => Widget (Near parts) where
    body (Near text range part parts) = together (By (pathOf text) range part) parts
