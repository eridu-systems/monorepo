-- | Moving about a tree in Miller columns (`Hekhal.Miller`), whatever the tree is: the filesystem, the agents of a runtime. The column the cursor is in lists the children of a node, with the cursor on one; the column of the node's parent is there once the cursor has been in it (the node the cursor starts in counts, its parent not until `h` goes there, and so on up); to the right is what the child selected holds, and what the first of its own children holds, as far as the screen shows. `l` goes into the child selected if it has children and `h` out to the parent, each leaving the cursor where it was the last time the cursor was in a node; Enter says which child is chosen and what is done with it is the app's; `q` and Escape close.
module Hekhal.Miller.Navigator (
    Source (..),
    Item (..),
    Navigator (directory),
    Choice (..),
    open,
    refresh,
    press,
    typing,
    selected,
    columns,
    focusedColumn,
    activeWindow,
    nodes,
) where

import Control.Applicative ((<|>))
import Data.List (find, findIndex)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Lens.Micro (set)

import Dub.Key (Key (..), Modifier (..))
import Hekhal.Miller (Column (..))
import Hekhal.Miller qualified as Miller
import Hekhal.Terminal.Widget (Coordinates (..), Focus (..), Grid (..), Identity (..), Widget (..), keyedRow)
import Hekhal.Text (Collapse (..), Flow, TextWidget (..), collapseL)
import Hekhal.Window (Window (..), handleKey, reveal, window)

-- | A tree, as far as moving in it asks: the parent of a node, the title of its column, its children, and what a node with none shows, if anything, laid out as its flow says.
data Source m node = Source
    { parent :: node -> Maybe node
    , title :: node -> Text
    , children :: node -> m [Item node]
    , text :: node -> m (Maybe Text)
    , flow :: Flow
    }

-- | A child, as its column's row has it: the node, what the row is called, what it looks like, and whether it has children, which `l` goes into. Two children of a node have different keys.
data Item node = Item {node :: node, key :: Identity, look :: TextWidget, expandable :: Bool}

data Shown node = Shown {items :: [Item node], column :: Column}

-- | The columns around a node, with what is remembered of where the cursor was in the nodes it has left. `directory` is the node whose children the cursor's column lists.
data Navigator node = Navigator
    { directory :: node
    , visited :: Set node
    , remembered :: Map node node
    , heading :: Text
    , items :: [Item node]
    , currentTree :: Widget
    , current :: Window
    , lefts :: [Shown node]
    , previews :: [Shown node]
    }

-- | What a key does to the columns: keep them, close them, or choose the child the cursor is on.
data Choice node = Stay (Navigator node) | Close | Chose (Navigator node) (Item node)

previewLimit :: Int
previewLimit = 1000

rowsOf :: [Item node] -> Widget
rowsOf items = Branch (Grid [keyedRow item.key [Leaf (set collapseL Collapsed item.look){gutter = 0}] | item <- items] True False)

listed :: Text -> Bool -> Bool -> [Item node] -> Int -> Column
listed title active selections items index = Column title (rowsOf items) (window (OnWidget [Coordinates (maybe (Number 0) (.key) (listToMaybe (drop index items))) 0])){active, selections}

indexOf :: (Eq node) => Maybe node -> [Item node] -> Int
indexOf wanted items = fromMaybe 0 (wanted >>= \node -> findIndex ((== node) . (.node)) items)

-- | The columns around a node on a screen of the size, with the cursor on the child of that node given first, or the one the cursor was on last time, or the first.
open :: (Monad m, Ord node) => Source m node -> Int -> Int -> node -> Maybe node -> m (Navigator node)
open source width height = build source width height Set.empty Map.empty

build :: (Monad m, Ord node) => Source m node -> Int -> Int -> Set node -> Map node node -> node -> Maybe node -> m (Navigator node)
build source width height before remembered directory wanted = do
    let visited = Set.insert directory before
    items <- source.children directory
    lefts <- leftsOf source visited directory
    let index = indexOf (wanted <|> Map.lookup directory remembered) items
    let current = listed (source.title directory) True True items index
    refreshed source width height Navigator{directory, visited, remembered, heading = source.title directory, items, currentTree = current.tree, current = current.cursor, lefts, previews = []}

leftsOf :: (Monad m, Ord node) => Source m node -> Set node -> node -> m [Shown node]
leftsOf source visited = go []
  where
    go shown node = case source.parent node of
        Just above | above `Set.member` visited -> do
            items <- source.children above
            go (Shown items (listed (source.title above) False True items (indexOf (Just node) items)) : shown) above
        _ -> pure shown

-- | The columns made again from the tree, the cursor staying on the child it is on, unless the cursor is in a text, which is left as it is.
refresh :: (Monad m, Ord node) => Source m node -> Int -> Int -> Navigator node -> m (Navigator node)
refresh source width height navigator
    | typing navigator = pure navigator
    | otherwise = build source width height navigator.visited navigator.remembered navigator.directory ((.node) <$> selected navigator)

previewsOf :: (Monad m, Ord node) => Source m node -> Map node node -> Int -> Item node -> m [Shown node]
previewsOf source remembered depth item
    | depth <= 0 = pure []
    | item.expandable = do
        children <- take previewLimit <$> source.children item.node
        let index = indexOf (Map.lookup item.node remembered) children
        further <- maybe (pure []) (previewsOf source remembered (depth - 1)) (listToMaybe (drop index children))
        pure (Shown children (listed (source.title item.node) False (not (null further)) children index) : further)
    | otherwise = maybe [] (\text -> [Shown [] (Miller.preview (source.title item.node) source.flow text)]) <$> source.text item.node

refreshed :: (Monad m, Ord node) => Source m node -> Int -> Int -> Navigator node -> m (Navigator node)
refreshed source width height navigator = do
    previews <- maybe (pure []) (previewsOf source navigator.remembered (Miller.followers (length navigator.lefts))) (selected navigator)
    pure (revealed width height navigator{previews})

revealed :: Int -> Int -> Navigator node -> Navigator node
revealed width height navigator = navigator{lefts = zipWith fitShown [0 ..] navigator.lefts, current = (fit focused (Column navigator.heading navigator.currentTree navigator.current)).cursor, previews = zipWith fitShown [focused + 1 ..] navigator.previews}
  where
    focused = focusedColumn navigator
    cols = columns navigator
    fit index column = let (innerWidth, innerHeight) = Miller.innerSize width height focused cols index in column{cursor = reveal column.tree innerWidth innerHeight column.cursor}
    fitShown index shown = shown{column = fit index shown.column}

-- | The child the cursor is on, if its column has any.
selected :: Navigator node -> Maybe (Item node)
selected navigator = case navigator.current.focus of
    OnWidget [Coordinates key _] -> find ((== key) . (.key)) navigator.items
    InText [Coordinates key _] -> find ((== key) . (.key)) navigator.items
    _ -> listToMaybe navigator.items

-- | Whether the cursor is in a text of its column, where keys edit and move in the text.
typing :: Navigator node -> Bool
typing navigator = case navigator.current.focus of
    InText _ -> True
    OnWidget _ -> False

-- | The columns as `Hekhal.Miller` lays them out: the parent's, if the cursor has been in it, the cursor's, and what follows.
columns :: Navigator node -> [Column]
columns navigator = map (.column) navigator.lefts <> [Column navigator.heading navigator.currentTree navigator.current] <> map (.column) navigator.previews

-- | The index of the column that the cursor is in.
focusedColumn :: Navigator node -> Int
focusedColumn navigator = length navigator.lefts

-- | The window that the cursor is in.
activeWindow :: Navigator node -> Window
activeWindow navigator = navigator.current

-- | The nodes of every column that is shown.
nodes :: Navigator node -> [node]
nodes navigator = [item.node | item <- concatMap (.items) navigator.lefts <> navigator.items <> concatMap (.items) navigator.previews]

-- | What a key does, on a screen of the size.
press :: (Monad m, Ord node) => Source m node -> Int -> Int -> Key -> [Modifier] -> Navigator node -> m (Choice node)
press source width height key modifiers navigator = case (key, modifiers) of
    (KChar 'q', []) | not (typing navigator) -> pure Close
    (KEsc, []) | not (typing navigator) -> pure Close
    (KEsc, []) -> through (KChar 'j') [MCtrl]
    (KEnter, []) | not (typing navigator) -> pure (maybe (Stay navigator) (Chose navigator) (selected navigator))
    (KChar 'l', []) | not (typing navigator) -> into
    (KRight, []) | not (typing navigator) -> into
    (KChar 'h', []) | not (typing navigator) -> out
    (KLeft, []) | not (typing navigator) -> out
    _ -> through key modifiers
  where
    through pressed pressedModifiers = do
        let (innerWidth, innerHeight) = Miller.innerSize width height (focusedColumn navigator) (columns navigator) (focusedColumn navigator)
        Stay <$> refreshed source width height navigator{current = fst (handleKey navigator.currentTree innerWidth innerHeight pressed pressedModifiers navigator.current)}
    into = case selected navigator of
        Just item | item.expandable -> browse item.node Nothing
        _ -> pure (Stay navigator)
    out = maybe (pure (Stay navigator)) (\above -> browse above (Just navigator.directory)) (source.parent navigator.directory)
    browse directory wanted = Stay <$> build source width height navigator.visited (maybe id (Map.insert navigator.directory . (.node)) (selected navigator) navigator.remembered) directory wanted
