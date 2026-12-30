-- | Whether arguments are what a tool's schema asks for. What it asks for in ways that "Merkavah.MCP.Schema" doesn't understand, the server judges.
module Merkavah.MCP.Check (wrongIn) where

import Data.Aeson (Object, Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Array (Array, array, listArray, (!))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Scientific (isInteger)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Merkavah.MCP.Schema

-- | What is wrong, each with the way to it: @#filter.limit has to be a whole number, not "five"@.
wrongIn :: Tool -> Value -> [Text]
wrongIn tool = wrong "" (schemaOf tool)

wrong :: Text -> Schema -> Value -> [Text]
wrong path schema value = case shape schema of
    Anything -> []
    Choice values
        | value `elem` values -> []
        | otherwise -> [named <> " can't be " <> short value <> ". " <> nearestTo value [word | String word <- values] <> "It is one of " <> listed (map short values) <> "."]
    Union ways -> case [(way, found) | way <- ways, let found = wrong path way value] of
        tried
            | null tried || any (null . snd) tried -> []
            -- of the one that it seems to be meant for
            | [found] <- [found | (way, found) <- tried, isKind way] -> found
            | otherwise -> [hasToBe (nubOrd [kind | way <- ways, Typed kinds _ <- [shape way], kind <- kinds])]
    Typed kinds keywords
        | not (null kinds), not (any (`fits` value) kinds) -> [hasToBe kinds]
        | Object given <- value -> wrongFields path schema keywords given
        | Array values <- value, Just items <- member "items" keywords, Nothing <- member "prefixItems" keywords -> concat (zipWith (\number -> wrong (path <> "[" <> Text.show number <> "]") (inside schema items)) [0 :: Int ..] (toList values))
        | otherwise -> []
  where
    named = if Text.null path then "What it takes" else "#" <> path
    hasToBe kinds = named <> (if null kinds then " can't be " else " has to be " <> Text.intercalate " or " (map kindName kinds) <> ", not ") <> short value <> "."
    isKind way = case shape way of
        Typed kinds _ -> any (`fits` value) kinds
        _ -> False

wrongFields :: Text -> Schema -> Keywords -> Object -> [Text]
wrongFields path schema keywords given = missing <> concatMap field (KeyMap.toList given)
  where
    missing = ["#" <> under name <> " is missing." | name <- needed keywords, not (KeyMap.member (Key.fromText name) given)]
    under name = if Text.null path then name else path <> "." <> name
    known = properties keywords
    names = foldMap (map Key.toText . KeyMap.keys) known
    -- JSON Schema lets others in if it says nothing of them, which nobody means who names some
    isClosed =
        not (any (`KeyMap.member` keywords) ["patternProperties", "if", "dependentSchemas", "$dynamicRef"]) && case member "additionalProperties" keywords of
            Nothing -> maybe False (const True) known
            others -> others == Just (Bool False)
    field (key, value) = case known >>= KeyMap.lookup key of
        Just inner -> wrong (under (Key.toText key)) (inside schema inner) value
        Nothing
            | isClosed -> ["There is no #" <> under (Key.toText key) <> ". " <> if null names then "It takes nothing." else nearestTo (String (Key.toText key)) names <> "There is " <> listed (map ("#" <>) names) <> "."]
            | otherwise -> []

fits :: Text -> Value -> Bool
fits kind value = case (kind, value) of
    ("string", String _) -> True
    ("integer", Number number) -> isInteger number
    ("number", Number _) -> True
    ("boolean", Bool _) -> True
    ("array", Array _) -> True
    ("object", Object _) -> True
    ("null", Null) -> True
    _ -> kind `notElem` ["string", "integer", "number", "boolean", "array", "object", "null"]

kindName :: Text -> Text
kindName = \case
    "string" -> "a text"
    "integer" -> "a whole number"
    "number" -> "a number"
    "boolean" -> "True or False"
    "array" -> "a list"
    "object" -> "an object"
    kind -> kind

short :: Value -> Text
short value = if Text.compareLength text 60 == GT then Text.take 60 text <> "…" else text
  where
    text = Lazy.toStrict (Lazy.take 61 (encodeToLazyText value))

listed :: [Text] -> Text
listed texts = Text.intercalate ", " (take 30 texts) <> if null (drop 30 texts) then "" else " and " <> Text.show (length texts - 30) <> " more"

nearestTo :: Value -> [Text] -> Text
nearestTo value names = case value of
    String text | Just name <- listToMaybe (sortOn (distance text) names) -> "The nearest is " <> Text.show (Text.take 100 name) <> ". "
    _ -> ""

-- | How many letters are to be added, taken away, changed or swapped with their neighbour, of the first hundred.
distance :: Text -> Text -> Int
distance from to = table ! (length left, length right)
  where
    (left, right) = (letters from, letters to)
    letters = Text.unpack . Text.toLower . Text.take 100
    letter side = listArray (1, length side) side
    (lefts, rights) = (letter left, letter right) :: (Array Int Char, Array Int Char)
    table = array ((0, 0), (length left, length right)) [((i, j), cost i j) | i <- [0 .. length left], j <- [0 .. length right]] :: Array (Int, Int) Int
    cost i 0 = i
    cost 0 j = j
    cost i j =
        minimum
            ( [table ! (i - 1, j) + 1, table ! (i, j - 1) + 1, table ! (i - 1, j - 1) + fromEnum (lefts ! i /= rights ! j)]
                <> [table ! (i - 2, j - 2) + 1 | i > 1, j > 1, lefts ! i == rights ! (j - 1), lefts ! (i - 1) == rights ! j]
            )
