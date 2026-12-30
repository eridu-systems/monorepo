-- | A server's tools and what their schemas say, as far as it is understood here.
module Merkavah.MCP.Schema (Tool (..), toolIn, mirrored, Schema, schemaOf, inside, at, described, Shape (..), shape, Keywords, member, needed, properties) where

import Control.Monad (guard)
import Data.Aeson (Object, Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAlphaNum, isAscii)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

data Tool = Tool
    { name, description :: Text
    , schema :: Value
    , headers :: [(Text, [Text])]
    -- ^ The arguments that HTTP has in headers too, by the header's name, each with the way to it.
    }
    deriving (Eq, Show)

-- | The tool that an entry of @tools/list@ is. One that breaks the rules for headers is none, as the specification has it.
toolIn :: Value -> Maybe Tool
toolIn = \case
    Object entry | Just (String name) <- KeyMap.lookup "name" entry -> do
        let schema = fromMaybe (Object mempty) (KeyMap.lookup "inputSchema" entry)
            description = case KeyMap.lookup "description" entry of
                Just (String text) -> text
                _ -> ""
        headers <- headersIn schema
        pure Tool{name, description, schema, headers}
    _ -> Nothing

-- | A schema in the whole that its references lead into, with those that led to it.
data Schema = Schema {whole :: Value, seen :: [Text], here :: Value}

schemaOf :: Tool -> Schema
schemaOf tool = Schema{whole = tool.schema, seen = [], here = tool.schema}

-- | The schema of a part of what the other is for, for which a reference may lead back to where it was.
inside :: Schema -> Value -> Schema
inside schema here = schema{seen = [], here}

-- | Another for the same, or for a part of it if one only reads the schema: no reference leads back.
at :: Schema -> Value -> Schema
at schema here = schema{here}

-- | What the server says of it.
described :: Schema -> Text
described schema = case schema.here of
    Object keywords | Just (String text) <- member "description" keywords -> text
    _ -> ""

type Keywords = Object

data Shape
    = -- | Nothing is known here of what it has to be.
      Anything
    | Choice [Value]
    | -- | At least one of them.
      Union [Schema]
    | -- | One of these types, if there are any, and what the schema says of it.
      Typed [Text] Keywords

-- | What a schema is once its references are followed. What combines schemas in ways that aren't understood here is 'Anything'.
shape :: Schema -> Shape
shape schema = case schema.here of
    Object keywords
        | Just (String reference) <- member "$ref" keywords -> case Text.stripPrefix "#" reference of
            Just way | reference `notElem` schema.seen, length schema.seen < 100, Just found <- follow schema.whole (filter (/= "") (Text.splitOn "/" way)) -> shape schema{seen = reference : schema.seen, here = found}
            _ -> Anything
        | Just value <- member "const" keywords -> Choice [value]
        | Just (Array values) <- member "enum" keywords -> Choice (toList values <> [Null | isNullable])
        | isPlain -> Typed kinds keywords
        | KeyMap.member "properties" keywords || length ways /= 1 -> Anything
        | [("allOf", [one])] <- ways -> shape (at schema one)
        | [(way, several)] <- ways, way /= "allOf" -> Union (map (at schema) several)
        | otherwise -> Anything
      where
        isNullable = member "nullable" keywords == Just (Bool True)
        ways = [(key, toList found) | key <- ["allOf", "anyOf", "oneOf"], Just (Array found) <- [member key keywords]]
        isPlain = not (any (`KeyMap.member` keywords) ["allOf", "anyOf", "oneOf"])
        kinds = case member "type" keywords of
            Just (String kind) -> kind : ["null" | isNullable]
            Just (Array several) -> [kind | String kind <- toList several]
            _ -> []
    _ -> Anything

member :: Key.Key -> Keywords -> Maybe Value
member = KeyMap.lookup

-- | The names that an object has to have.
needed :: Keywords -> [Text]
needed keywords = case member "required" keywords of
    Just (Array names) -> nubOrd [name | String name <- toList names]
    _ -> []

properties :: Keywords -> Maybe Object
properties keywords = case member "properties" keywords of
    Just (Object found) -> Just found
    _ -> Nothing

follow :: Value -> [Text] -> Maybe Value
follow value = \case
    [] -> Just value
    step : rest | Object fields <- value -> KeyMap.lookup (Key.fromText (Text.replace "~0" "~" (Text.replace "~1" "/" step))) fields >>= (`follow` rest)
    _ -> Nothing

-- | The arguments to mirror into headers, or nothing if one breaks a rule: that the names are tokens, no two alike, of primitive types, and reached by properties alone.
headersIn :: Value -> Maybe [(Text, [Text])]
headersIn schema = do
    found <- sequence (reached [] schema)
    let names = map (Text.toLower . fst) found
    guard (length (nubOrd names) == length names && length found == marks schema)
    pure found
  where
    reached way = \case
        Object fields ->
            [named (reverse way) fields name | Just name <- [KeyMap.lookup mark fields]] <> case KeyMap.lookup "properties" fields of
                Just (Object found) -> concat [reached (Key.toText key : way) inner | (key, inner) <- KeyMap.toList found]
                _ -> []
        _ -> []
    named way fields = \case
        String name | not (Text.null name), Text.all isToken name, KeyMap.lookup "type" fields `elem` map (Just . String) ["string", "integer", "boolean"] -> Just (name, way)
        _ -> Nothing
    isToken character = isAscii character && (isAlphaNum character || character `elem` ("!#$%&'*+-.^_`|~" :: String))
    marks = \case
        Object fields -> length [() | Just (String _) <- [KeyMap.lookup mark fields]] + sum (map marks (toList fields))
        Array values -> sum (map marks (toList values))
        _ -> 0 :: Int
    mark = "x-mcp-header"

-- | What the headers of a call have, by their names.
mirrored :: Tool -> Object -> [(Text, Text)]
mirrored tool arguments = [(name, text) | (name, way) <- tool.headers, Just value <- [follow (Object arguments) way], Just text <- [written value]]
  where
    written = \case
        String text -> Just text
        Bool truth -> Just (if truth then "true" else "false")
        Number number | (whole, 0) <- properFraction (toRational number) -> Just (Text.show (whole :: Integer))
        _ -> Nothing
