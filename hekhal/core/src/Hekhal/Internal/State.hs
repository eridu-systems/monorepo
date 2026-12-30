{-# LANGUAGE UndecidableInstances #-}

-- | A page's state as JSON at paths of its fields' names, by which what somebody did to it is kept and taken back. It outlives a version of the page that had other fields.
module Hekhal.Internal.State (
    State,
    Path,
    Edit (..),
    between,
    back,
    redone,
    View,
    seen,
    viewed,
    valueAt,
) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON, ToJSON (toJSON), Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseJSON, parseMaybe)
import Data.Function (on)
import Data.List (groupBy, inits, isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Typeable (Typeable)
import Data.Vector ((!?), (//))
import Data.Vector qualified as Vector
import GHC.Generics
import Text.Read (readMaybe)

-- | What can be a page's state: a record, or a type with one constructor.
type State state = (Typeable state, Generic state, Fields (Rep state))

-- | The names of fields, the keys of maps and the places in lists, the outermost first.
type Path = [Text]

-- | What was at a path before and after, if anything was. Of a text it is only the part that differs, between so many characters before it and after it.
data Edit = Edit {path :: Path, around :: Maybe (Int, Int), was, is :: Maybe Value}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | What makes one value the other, in as small parts as there are. A list that has become longer or shorter is one.
between :: Path -> Maybe Value -> Maybe Value -> [Edit]
between path was is = case (was, is) of
    _ | was == is -> []
    (Just (Object one), Just (Object other)) -> concat [between (path <> [Key.toText key]) (KeyMap.lookup key one) (KeyMap.lookup key other) | key <- KeyMap.keys (KeyMap.union one other)]
    (Just (Array one), Just (Array other)) | length one == length other -> concat (zipWith3 (\index before after -> between (path <> [Text.show index]) (Just before) (Just after)) [0 :: Int ..] (Vector.toList one) (Vector.toList other))
    (Just (String one), Just (String other)) ->
        let (before, one', other') = fromMaybe ("", one, other) (Text.commonPrefixes one other)
            (after, one'', other'') = fromMaybe ("", Text.reverse one', Text.reverse other') (Text.commonPrefixes (Text.reverse one') (Text.reverse other'))
         in [Edit{path, around = Just (Text.length before, Text.length after), was = Just (String (Text.reverse one'')), is = Just (String (Text.reverse other''))}]
    _ -> [Edit{path, around = Nothing, was, is}]

-- | Has what an edit did as it was before, or as it was after again, if it still is as that left it.
back, redone :: (State state) => Edit -> state -> state
back edit = replaced edit edit.is edit.was
redone edit = replaced edit edit.was edit.is

replaced :: (State state) => Edit -> Maybe Value -> Maybe Value -> state -> state
replaced edit old new state = case (edit.around, valueAt state edit.path, old, new) of
    (Just (before, after), Just (String text), Just (String part), Just (String other))
        | Text.length text == before + Text.length part + after
        , (start, rest) <- Text.splitAt before text
        , Just end <- Text.stripPrefix part rest ->
            putAll (Just (String (start <> other <> end)))
    (Nothing, value, _, _) | value == old -> putAll new
    _ -> state
  where
    putAll value = viewed (Map.singleton edit.path value) state

-- | What people have changed of a state, as it is now. No path in it goes on from another.
type View = Map Path (Maybe Value)

-- | With what is at a path.
seen :: Path -> Maybe Value -> View -> View
seen path value view = case listToMaybe [(outer, within) | outer <- inits path, Just (Just within) <- [Map.lookup outer view]] of
    Just (outer, within) -> Map.insert outer (putIn (drop (length outer) path) value (Just within)) view
    Nothing -> Map.insert path value (Map.filterWithKey (\other _ -> not (path `isPrefixOf` other)) view)

-- | A state with what people had changed of it, but for what it can't have any more.
viewed :: (State state) => View -> state -> state
viewed view state = foldl' field state (groupBy ((==) `on` take 1 . fst) (Map.toAscList view))
  where
    field now changes = fromMaybe (foldl' (\before change -> fromMaybe before (put [change] before)) now changes) (put changes now)

-- | With other values at paths in one field, if it can have them.
put :: (State state) => [(Path, Maybe Value)] -> state -> Maybe state
put changes state = do
    name <- listToMaybe (concatMap fst (take 1 changes))
    value <- valueAt state [name]
    new <- foldl' (\now (path, part) -> putIn (drop 1 path) part now) (Just value) changes
    to <$> with name new (from state)

-- | What is at a path, if anything is. To ask one state for many is as cheap as for one.
valueAt :: (State state) => state -> Path -> Maybe Value
valueAt state = \case
    name : rest -> Map.lookup name fields >>= getIn rest
    [] -> Nothing
  where
    fields = Map.fromList (fieldsOf (from state))

getIn :: Path -> Value -> Maybe Value
getIn path value = case path of
    [] -> Just value
    name : rest -> case value of
        Object fields -> KeyMap.lookup (Key.fromText name) fields >>= getIn rest
        Array values -> readMaybe (Text.unpack name) >>= (values !?) >>= getIn rest
        _ -> Nothing

putIn :: Path -> Maybe Value -> Maybe Value -> Maybe Value
putIn path new = \case
    _ | [] <- path -> new
    Just (Object fields) | name : rest <- path, let key = Key.fromText name -> Just (Object (maybe (KeyMap.delete key) (KeyMap.insert key) (putIn rest new (KeyMap.lookup key fields)) fields))
    Just (Array values) | name : rest <- path, Just index <- readMaybe (Text.unpack name), Just within <- values !? index -> Just (Array (values // [(index, fromMaybe within (putIn rest new (Just within)))]))
    was -> was

-- | The fields of a record, of which only those that are looked at are made JSON.
class Fields rep where
    fieldsOf :: rep x -> [(Text, Value)]

    -- | With another value of a field, if there is one of the name that can have it.
    with :: Text -> Value -> rep x -> Maybe (rep x)

instance (Fields rep) => Fields (D1 meta rep) where
    fieldsOf (M1 rep) = fieldsOf rep
    with name value (M1 rep) = M1 <$> with name value rep

instance (Fields rep) => Fields (C1 meta rep) where
    fieldsOf (M1 rep) = fieldsOf rep
    with name value (M1 rep) = M1 <$> with name value rep

instance (Fields one, Fields other) => Fields (one :*: other) where
    fieldsOf (one :*: other) = fieldsOf one <> fieldsOf other
    with name value (one :*: other) = ((:*: other) <$> with name value one) <|> ((one :*:) <$> with name value other)

instance Fields U1 where
    fieldsOf _ = []
    with _ _ _ = Nothing

instance (Selector meta, ToJSON a, FromJSON a) => Fields (S1 meta (K1 kind a)) where
    fieldsOf field@(M1 (K1 value)) = [(Text.pack (selName field), toJSON value)]
    with name value field@(M1 (K1 _))
        | name == Text.pack (selName field) = M1 . K1 <$> parseMaybe parseJSON value
        | otherwise = Nothing
