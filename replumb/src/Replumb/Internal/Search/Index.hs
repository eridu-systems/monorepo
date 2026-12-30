-- | What is searched: every name the session can see with its type, and the matching of a query against it.
module Replumb.Internal.Search.Index (
    Entity (..),
    Description (..),
    Index,
    Instances,
    Quality (..),
    build,
    encode,
    decode,
    search,
    exporters,
    moduleOrder,
) where

import Codec.CBOR.Read qualified as CBOR.Read
import Codec.Serialise (Serialise)
import Codec.Serialise qualified as Serialise
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Ord qualified as Ord
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Replumb.Haskell (Name (..), Namespace (..), TypeExpression (..))
import Replumb.Internal.Quoter (explanation, quoterNamed)
import Replumb.Internal.Search.Type (Signature (..), Synonym, Type (..))
import Replumb.Internal.Search.Type qualified as Type
import Replumb.Match (Match (..))

-- | How a name matched, best first: its type is the query up to the renaming of variables, or an instance of it (the query's types in place of the name's variables), or either with the arguments in another order; or the query is part of its name.
data Quality = Exact | Instance | Reordered | Named
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | What a name is: a value with its type, or a declaration of a type or class, as one line.
data Description = Value Signature | Declaration !Text
    deriving stock (Generic)

instance Serialise Description

-- | A name that a module exports, from the module that is shortest to import.
data Entity = Entity
    { name :: !Text
    , moduleName :: !Text
    , description :: Description
    }
    deriving stock (Generic)

instance Serialise Entity

-- | For each class, the heads of the types it has instances for, @Nothing@ for an instance of any type.
type Instances = Map.Map Text (Set.Set (Maybe Text))

-- | The entities, with what the matching of types needs. They stay encoded, one after another under the 'initial' of their names, and a search decodes each as it comes to it ('matching').
data Index = Index
    { instances :: Instances
    , synonyms :: Map.Map Text Synonym
    , entities :: !(Map.Map Text ByteString)
    }

-- | What the entities are kept by, so that a name is looked up among few.
initial :: Text -> Text
initial = Text.take 2

-- | The index of the entities, whose types still hold the synonyms of the table, by name and defining module, as written.
build :: Map.Map (Text, Text) Synonym -> Instances -> [Entity] -> Index
build table !instances declared = Index{instances, synonyms, entities}
  where
    !synonyms = Map.fromListWith (\_ earlier -> earlier) [(name, synonym) | ((name, _), synonym) <- Map.toList table]
    entities = Map.map LazyByteString.toStrict (Map.fromListWith (<>) [(initial entity.name, Serialise.serialise (described entity)) | entity <- declared])
    described entity = entity{description = expanded entity.description}
    expanded = \case
        Value Signature{context, body} -> Value Signature{context = map (Type.expand lookupSynonym) context, body = Type.expand lookupSynonym body}
        other -> other
    lookupSynonym name home = Map.lookup (name, home) table

-- | The index as 'decode' reads it.
encode :: Index -> LazyByteString.ByteString
encode Index{instances, synonyms, entities} = Serialise.serialise entities <> Serialise.serialise (instances, synonyms)

-- | What 'encode' made. Bytes that aren't an index throw, those of a part once a search needs it.
decode :: ByteString -> Index
decode bytes = Index{instances, synonyms, entities}
  where
    (tables, entities) = first (LazyByteString.fromStrict bytes)
    (instances, synonyms) = snd (first tables)

first :: (Serialise value) => LazyByteString.ByteString -> (LazyByteString.ByteString, value)
first = either Exception.throw id . CBOR.Read.deserialiseFromBytes Serialise.decode

matching :: (Entity -> Maybe found) -> ByteString -> [found]
matching judge = go . LazyByteString.fromStrict
  where
    go remaining
        | LazyByteString.null remaining = []
        | (after, entity) <- first remaining = maybe id (:) (judge entity) (go after)

-- | The best matches of the query, best first, how each matched. A query that is a type matches the names whose types it is an instance of, up to the renaming of variables and the order of arguments; any other is part of a name, or the name of a quotation, which comes first.
search :: Index -> Text -> [(Quality, Match Name TypeExpression)]
search index query = case Text.strip query of
    "" -> []
    wanted -> case Type.parseSignature wanted of
        Right signature | isType signature -> take limit (typed index signature)
        _ -> take limit ([(Named, Match{location = Name Nothing wanted, body = TypeExpression (explanation quoter)}) | Just quoter <- [quoterNamed wanted]] <> named index wanted)
  where
    isType Signature{context, body} =
        not (null context) || case body of
            Variable _ -> False
            Constructor _ _ -> False
            _ -> True
    limit = 50

type Substitution = Map.Map Text Type

typed :: Index -> Signature -> [(Quality, Match Name TypeExpression)]
typed Index{instances, synonyms, entities} Signature{context = queryContext, body = queryBody} = [match quality entity | (_, quality, entity) <- List.sortOn (\(key, _, _) -> key) (foldMap (matching attempt) entities)]
  where
    (queryArguments, queryResult) = Type.peel (Type.expand (\name _ -> Map.lookup name synonyms) queryBody)
    given = Set.fromList [(cls, variable) | constraint <- queryContext, (Constructor cls _, [Variable variable]) <- [Type.spine constraint]]
    attempt entity = Maybe.listToMaybe do
        Value Signature{context, body} <- [entity.description]
        let (arguments, result) = Type.peel body
        Monad.guard (length arguments == length queryArguments)
        start <- Maybe.maybeToList (matchType result queryResult Map.empty)
        (quality, substitution) <- ordered arguments start <> permuted arguments start
        unmet <- Maybe.maybeToList (unmetConstraints instances given context substitution)
        pure ((quality, unmet, Ord.Down (constants body), Text.length entity.name, entity.name, moduleOrder entity.moduleName), quality, entity)
    ordered arguments start = [(if renamed substitution then Exact else Instance, substitution) | substitution <- Maybe.maybeToList (Monad.foldM (\found (argument, wanted) -> matchType argument wanted found) start (zip arguments queryArguments))]
    permuted arguments start = [(Reordered, substitution) | length queryArguments > 1, substitution <- permutedMatch arguments queryArguments start]
    constants type_ = case Type.whnf type_ of
        Constructor _ _ -> 1 :: Int
        Application function argument -> constants function + constants argument
        _ -> 0

matchType :: Type -> Type -> Substitution -> Maybe Substitution
matchType entry wanted substitution = case (Type.whnf entry, Type.whnf wanted) of
    (Variable name, _) -> case Map.lookup name substitution of
        Nothing -> Just (Map.insert name wanted substitution)
        Just bound -> if sameType bound wanted then Just substitution else Nothing
    (Constructor left _, Constructor right _) | left == right -> Just substitution
    (Application function argument, Application wantedFunction wantedArgument) -> matchType function wantedFunction substitution >>= matchType argument wantedArgument
    _ -> Nothing

sameType :: Type -> Type -> Bool
sameType left right = case (Type.whnf left, Type.whnf right) of
    (Variable a, Variable b) -> a == b
    (Constructor a _, Constructor b _) -> a == b
    (Application function argument, Application otherFunction otherArgument) -> sameType function otherFunction && sameType argument otherArgument
    _ -> False

permutedMatch :: [Type] -> [Type] -> Substitution -> [Substitution]
permutedMatch [] _ substitution = [substitution]
permutedMatch (argument : arguments) wanted substitution =
    [ final
    | (chosen, others) <- picks wanted
    , Just matched <- [matchType argument chosen substitution]
    , final <- permutedMatch arguments others matched
    ]
  where
    picks types = [(chosen, before <> after) | (before, chosen : after) <- zip (List.inits types) (List.tails types)]

renamed :: Substitution -> Bool
renamed substitution = length variables == Map.size substitution && Set.size (Set.fromList variables) == length variables
  where
    variables = [name | Variable name <- map Type.whnf (Map.elems substitution)]

unmetConstraints :: Instances -> Set.Set (Text, Text) -> [Type] -> Substitution -> Maybe Int
unmetConstraints instances given context substitution = sum <$> traverse check context
  where
    check constraint = case Type.spine constraint of
        (Constructor cls _, [argument])
            | Just heads <- Map.lookup cls instances -> case headOf (instantiate argument) of
                Constructor occurrence _ -> if Set.member (Just occurrence) heads || Set.member Nothing heads then Just 0 else Nothing
                Variable variable
                    | "?" `Text.isPrefixOf` variable || Set.member (cls, variable) given -> Just 0
                    | otherwise -> Just 1
                _ -> Just 0
        _ -> Just 0
    instantiate = \case
        Variable name -> Map.findWithDefault (Variable ("?" <> name)) name substitution
        Application function argument -> Application (instantiate function) (instantiate argument)
        Alias _ expanded -> instantiate expanded
        other -> other
    headOf type_ = case Type.whnf type_ of
        Application function _ -> headOf function
        other -> other

named :: Index -> Text -> [(Quality, Match Name TypeExpression)]
named Index{entities} wanted = [match Named entity | (_, entity) <- List.sortOn fst (foldMap (matching (\entity -> (,entity) <$> rank entity)) entities)]
  where
    lowered = Text.toLower wanted
    rank entity@Entity{name}
        | name == wanted = Just (0 :: Int, Text.length name, name, moduleOrder entity.moduleName)
        | Text.toLower name == lowered = Just (1, Text.length name, name, moduleOrder entity.moduleName)
        | lowered `Text.isPrefixOf` Text.toLower name = Just (2, Text.length name, name, moduleOrder entity.moduleName)
        | lowered `Text.isInfixOf` Text.toLower name = Just (3, Text.length name, name, moduleOrder entity.moduleName)
        | otherwise = Nothing

-- | The modules to import the things of exactly this name from, best first.
exporters :: Index -> Namespace -> Text -> [Text]
exporters Index{entities} namespace wanted = List.nub (List.sortOn moduleOrder (foldMap (matching (\Entity{name, moduleName, description} -> if name == wanted && namespaceOf description == namespace then Just moduleName else Nothing)) (Map.lookup (initial wanted) entities)))

namespaceOf :: Description -> Namespace
namespaceOf = \case
    Value _ -> Values
    Declaration _ -> Types

-- | How modules are ranked as the one to show a name from, and between names that are otherwise equal: @Prelude@ first, then the others by the length of their names, last the compiler's own and the internal ones.
moduleOrder :: Text -> (Int, Int, Text)
moduleOrder module_ = (publicness, Text.length module_, module_)
  where
    publicness
        | module_ == "Prelude" = 0
        | "GHC." `Text.isPrefixOf` module_ || ".Internal" `Text.isInfixOf` module_ = 2
        | otherwise = 1

match :: Quality -> Entity -> (Quality, Match Name TypeExpression)
match quality entity = (quality, Match{location = Name (Just namespace) (entity.moduleName <> "." <> entity.name), body = TypeExpression type_})
  where
    (namespace, type_) = case entity.description of
        Value signature -> (Values, Type.renderSignature signature)
        Declaration line -> (Types, line)
