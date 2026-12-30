-- | What makes a session again: its definitions by their hashes, and which of them each name means.
--
-- A definition names all that it uses by hash, so a snapshot has what each was compiled with, whatever has replaced it since. The bytes of saved values, and the texts of loaded files, are kept apart, by their own hashes: whoever keeps a snapshot keeps them too, or does without the values.
module Replumb.Snapshot (
    -- * Snapshots
    Snapshot (..),
    Change (..),
    empty,
    difference,
    apply,
    isNothingNew,
    staying,
    valuesIn,
    reachable,
    needed,

    -- * What is in them
    Hash,
    hashOf,
    hashOfBytes,
    hashToText,
    Name (..),
    Definition (..),
    Content (..),
    Settings (..),
    Place (..),
) where

import BLAKE3 qualified
import Codec.Serialise (Serialise)
import Codec.Serialise qualified as Serialise
import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)

-- | The hash of a value, by which it is found.
newtype Hash = Hash Text
    deriving newtype (Eq, Ord, Show, Serialise, ToJSON, FromJSON, ToJSONKey, FromJSONKey)

hashToText :: Hash -> Text
hashToText (Hash text) = text

hashOf :: (Serialise value) => value -> Hash
hashOf = hashOfBytes . Lazy.toStrict . Serialise.serialise

hashOfBytes :: ByteString -> Hash
hashOfBytes bytes = Hash (Text.pack (show (BLAKE3.hash @BLAKE3.DEFAULT_DIGEST_LEN @(BLAKE3.Digest BLAKE3.DEFAULT_DIGEST_LEN) Nothing [bytes])))

-- | A name in scope. Constructors, fields and methods are values, and classes are types.
data Name = Value Text | Type Text
    deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (Serialise)

instance ToJSON Name where
    toJSON = \case
        Value text -> toJSON text
        Type text -> toJSON ("type " <> text)

instance FromJSON Name where
    parseJSON value = (\text -> maybe (Value text) Type (Text.stripPrefix "type " text)) <$> parseJSON value

-- | Something that a session defined, with the settings it was compiled with, and all that it was compiled with of what was defined before, each with the names of it that were in scope.
data Definition = Definition
    { content :: Content
    , uses :: Map Hash (Set Name)
    , settings :: Hash
    , instances :: [Set Hash]
    -- ^ The classes and types of each instance that it makes and has no class or type of its own in. Code that uses all of them may use the instance.
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON)

data Content
    = -- | Functions, types, instances and @let@s, as they were typed.
      Written Text
    | -- | What an action bound the name to: a value of this type, whose constructors are of these modules, with the hashes of the type's constructors and fields, which the bytes don't name, and of the bytes.
      -- 'derived' are the types whose instances the session made up to save it, by their definitions.
      Saved {variable :: Text, typeName :: Text, modules :: [Text], shape :: Hash, value :: Hash, derived :: Map Hash (Set Name)}
    | -- | A name that an action bound to what can't be saved, why it is nowhere but in the session, the statement, and some of what showing it gave.
      Stays {variable :: Text, why :: Text, source :: Text, shown :: Maybe Text}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON)

-- | The imports, as code writes them, and the flags of the language extensions that aren't as they were at first.
data Settings = Settings {imports :: [Text], extensions :: [Text]}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON)

-- | Where statements run: the directory, what the scopes entered ("Replumb.Nix") add for commands, the files that were loaded, with the hashes of their texts, and the program whose session it was, by its @$REPLUMB_PROGRAM@.
data Place = Place {directory :: Maybe FilePath, paths :: [FilePath], variables :: Map String String, files :: [(FilePath, Hash)], program :: Maybe FilePath}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON)

-- | A definition is in scope with the names that mean it, or with none where only its instances matter.
data Snapshot = Snapshot
    { definitions :: Map Hash Definition
    , allSettings :: Map Hash Settings
    , scope :: Map Hash (Set Name)
    , settings :: Maybe Hash
    , place :: Place
    , number :: Int
    -- ^ How many statements have ended in the session, and in those that it was made from.
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON)

-- | A session that nothing was run in.
empty :: Snapshot
empty = Snapshot{definitions = Map.empty, allSettings = Map.empty, scope = Map.empty, settings = Nothing, place = Place{directory = Nothing, paths = [], variables = Map.empty, files = [], program = Nothing}, number = 0}

-- | What makes a later snapshot of an earlier one. A definition is out of scope where nothing is said of its names.
data Change = Change
    { definitions :: Map Hash Definition
    , allSettings :: Map Hash Settings
    , scope :: Map Hash (Maybe (Set Name))
    , settings :: Maybe Hash
    , place :: Maybe Place
    -- ^ This and the settings are nothing where they are as they were.
    , number :: Int
    -- ^ The later one's. Changes apply in the order of these, and those of statements that ran at once can come out of it.
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise, ToJSON, FromJSON)

-- | Whether it changes nothing but the number.
isNothingNew :: Change -> Bool
isNothingNew change = Map.null change.definitions && Map.null change.allSettings && Map.null change.scope && change.settings == Nothing && change.place == Nothing

-- | From the first to the second.
difference :: Snapshot -> Snapshot -> Change
difference before after =
    Change
        { definitions = after.definitions Map.\\ before.definitions
        , allSettings = after.allSettings Map.\\ before.allSettings
        , scope = Map.differenceWith (\now earlier -> if now == earlier then Nothing else Just now) (Just <$> after.scope) (Just <$> before.scope) <> (Nothing <$ before.scope Map.\\ after.scope)
        , settings = if after.settings == before.settings then Nothing else after.settings
        , place = if after.place == before.place then Nothing else Just after.place
        , number = after.number
        }

-- | The later snapshot, without what no name in it leads to any more.
apply :: Change -> Snapshot -> Snapshot
apply change before = Snapshot{definitions, allSettings, scope, settings, place = fromMaybe before.place change.place, number = change.number}
  where
    settings = change.settings <|> before.settings
    scope = Map.mapMaybe id (change.scope <> (Just <$> before.scope))
    known = change.definitions <> before.definitions
    definitions = Map.restrictKeys known (reachable known (Map.keysSet scope))
    allSettings = Map.restrictKeys (change.allSettings <> before.allSettings) (foldMap Set.singleton settings <> foldMap (Set.singleton . (.settings)) definitions)

-- | The names that a session made from the snapshot elsewhere would not have, each with why.
staying :: Snapshot -> Map Name Text
staying snapshot = Map.fromList [(name, reason) | (hash, names) <- Map.toList snapshot.scope, Just reason <- [why hash], name <- Set.toList names]
  where
    why hash = listToMaybe [reason | Just Definition{content = Stays{why = reason}} <- map (`Map.lookup` snapshot.definitions) (Set.toList (reachable snapshot.definitions (Set.singleton hash)))]

-- | The saved values and loaded files whose bytes the session needs.
valuesIn :: Snapshot -> Set Hash
valuesIn snapshot = Set.fromList ([value | Definition{content = Saved{value}} <- Map.elems snapshot.definitions] <> map snd snapshot.place.files)

-- | The definitions, and all that they use.
reachable :: Map Hash Definition -> Set Hash -> Set Hash
reachable definitions = go Set.empty
  where
    go found waiting = case Set.minView waiting of
        Nothing -> found
        Just (hash, rest)
            | hash `Set.member` found -> go found rest
            | otherwise -> go (Set.insert hash found) (rest <> foldMap (Map.keysSet . (.uses)) (Map.lookup hash definitions))

-- | What code has a use for that uses these definitions: all that they use, and of the others those with an instance that it may use.
needed :: Map Hash Definition -> Set Hash -> Set Hash -> Set Hash
needed definitions others used
    | Set.null more = found
    | otherwise = needed definitions (others Set.\\ more) (found <> more)
  where
    found = reachable definitions used
    more = Set.filter (maybe False (any (`Set.isSubsetOf` found) . (.instances)) . (`Map.lookup` definitions)) (others Set.\\ found)
