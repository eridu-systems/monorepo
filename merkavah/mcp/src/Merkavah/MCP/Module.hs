-- | A server's tools as a Haskell module. What the server wrote is in it as string literals and in quotes in comments, and nowhere else.
module Merkavah.MCP.Module (Function (..), functions, signature, Module (..), moduleOf, moduleName) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isUpper, toLower, toUpper)
import Data.List (intercalate, mapAccumL)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Merkavah.MCP.Call (Server (..))
import Merkavah.MCP.Schema

-- | A tool and the name of its function.
data Function = Function {name :: Text, tool :: Tool}

-- | The tools with names that Haskell takes, no two alike.
functions :: [Tool] -> [Function]
functions = snd . mapAccumL named reserved
  where
    named taken tool =
        let name = head' (filter (`Set.notMember` taken) (wanted : [wanted <> Text.show number | number <- [2 :: Int ..]]))
            wanted = Text.take 80 (identifier tool.name)
         in (Set.insert name taken, Function{name, tool})
    head' = foldr const ""
    reserved = Set.fromList ["case", "class", "data", "default", "deriving", "do", "else", "foreign", "forall", "if", "import", "in", "infix", "infixl", "infixr", "instance", "let", "mdo", "module", "newtype", "of", "pattern", "proc", "rec", "static", "then", "type", "where"]

-- | @create_issue@, @createIssue@ and @API-create-issue@ are @createIssue@, @createIssue@ and @apiCreateIssue@.
identifier :: Text -> Text
identifier text = case parts text of
    [] -> "tool"
    first : rest
        | Text.any isDigit (Text.take 1 first) -> "tool" <> Text.concat (first : map capital rest)
        | Text.all (\character -> isUpper character || isDigit character) first -> Text.concat (Text.toLower first : map capital rest)
        | otherwise -> Text.concat (onFirst toLower first : map capital rest)

parts :: Text -> [Text]
parts = filter (not . Text.null) . Text.split (\character -> not (isAsciiLower character || isAsciiUpper character || isDigit character))

capital :: Text -> Text
capital = onFirst toUpper

onFirst :: (Char -> Char) -> Text -> Text
onFirst change text = Text.map change (Text.take 1 text) <> Text.drop 1 text

-- | The module of the server of this name: @linear@ is @Linear@.
moduleName :: Text -> Text
moduleName name = case Text.concat (map capital (parts name)) of
    found | Text.any isAsciiUpper (Text.take 1 found) -> found
    found -> "Server" <> found

-- | An argument, or a field in one, by the way to it: @filter.state@, and @labels[].name@ in a list.
data Argument = Argument {path :: Text, isNeeded :: Bool, kind, description :: Text}

-- | The arguments of a tool with all that is in them, as far as two hundred go: a schema is short, but what its references unfold to needn't be.
arguments :: Tool -> [Argument]
arguments = take 200 . within "" . schemaOf

within :: Text -> Schema -> [Argument]
within path schema = case shape schema of
    Union ways | [one] <- filter (not . isNull) ways -> within path one
    Typed _ keywords
        | Just fields <- properties keywords ->
            let first = filter ((`KeyMap.member` fields) . Key.fromText) (needed keywords)
                others = [name | name <- map Key.toText (KeyMap.keys fields), name `Set.notMember` Set.fromList first]
             in concat [argument (name `elem` first) name (at schema (fromMaybe Null (KeyMap.lookup (Key.fromText name) fields))) | name <- first <> others]
        | Just items <- member "items" keywords -> within (path <> "[]") (at schema items)
    _ -> []
  where
    argument isNeeded name inner =
        let way = if Text.null path then name else path <> "." <> name
         in Argument{path = way, isNeeded, kind = Text.pack (cut 4_000 (kindOf (const "object") inner)), description = described inner} : within way inner

isNull :: Schema -> Bool
isNull schema = case shape schema of
    Typed ["null"] _ -> True
    Choice [Null] -> True
    _ -> False

cut :: Int -> String -> String
cut size text = case splitAt size text of
    (all', "") -> all'
    (first, _) -> first <> " \8230"

-- | What a value has to be, in words, given what to say of an object whose fields are known. It can be very long, and is made as it is read.
kindOf :: (Schema -> String) -> Schema -> String
kindOf object schema = case shape schema of
    Anything -> "any JSON"
    Choice [value] -> written value
    Choice values -> "one of " <> intercalate ", " (map written values)
    Union ways@(_ : _ : _) | length (filter (not . isNull) ways) > 1 -> intercalate " or " (map (kindOf fields) ways)
    Union ways -> intercalate " or " (map (kindOf object) ways)
    Typed [] keywords | Nothing <- properties keywords -> "any JSON"
    Typed [] _ -> object schema
    Typed kinds keywords -> intercalate " or " (map (named keywords) kinds)
  where
    named keywords = \case
        "string" -> "text"
        "integer" -> "whole number"
        "boolean" -> "true or false"
        "array" -> "list" <> foldMap ((" of " <>) . kindOf object . at schema) (member "items" keywords)
        "object" | Just _ <- properties keywords -> object schema
        other -> Text.unpack other
    written = Lazy.unpack . encodeToLazyText
    -- the fields, where no lines of their own have them
    fields inner = case shape inner of
        Typed _ keywords | Just found <- properties keywords -> "{" <> intercalate ", " [Text.unpack (Key.toText name) <> ['?' | Key.toText name `notElem` needed keywords] <> ": " <> kindOf fields (at inner value) | (name, value) <- KeyMap.toList found] <> "}"
        _ -> "object"

-- | The function's name and the arguments that it takes, on a line: @createIssue: team, title, priority?@
signature :: Function -> Text
signature function = Text.intercalate ": " (function.name : [Text.intercalate ", " names | not (null names)])
  where
    names = [printable argument.path <> (if argument.isNeeded then "" else "?") | argument <- arguments function.tool, not (Text.any (`elem` (".[" :: String)) argument.path)]
    printable = Text.map (\character -> if isControl character then ' ' else character)

-- | A module's source, and the functions that it has: as many as fit into a megabyte.
data Module = Module {source :: Text, functions :: [Function]}

-- | The module of the server's tools, with what it says of itself.
moduleOf :: Server -> Text -> [Tool] -> Module
moduleOf server instructions tools = Module{functions = map fst fitting, source}
  where
    fitting = [(function, text) | (function, text, size) <- zip3 every texts (drop 1 (scanl (+) 0 (map Text.length texts))), size <= 1_000_000]
    every = functions tools
    texts = map functionText every
    source =
        Text.unlines
            ( [ "{-# LANGUAGE GHC2024 #-}"
              , "{-# OPTIONS_GHC -O0 #-}"
              ]
                <> commented (escaped server.name <> ", over MCP." : if Text.null (Text.strip instructions) then [] else ["", "It says of itself: " <> quoted (Text.take 2000 instructions)])
                <> [ "module " <> moduleName server.name <> " (" <> Text.intercalate ", " [function.name | (function, _) <- fitting] <> ") where"
                   , "import Merkavah.MCP.Call qualified as MCP"
                   , "import Prelude qualified"
                   , "mcp'server :: MCP.Server"
                   , "mcp'server = MCP.Server " <> Text.show server.socket <> " " <> Text.show server.name
                   ]
            )
            <> Text.concat (map snd fitting)

functionText :: Function -> Text
functionText Function{name, tool} =
    Text.unlines
        ( commented (quoted (if Text.null tool.description then tool.name else tool.description) : concatMap (\argument -> ["", about argument]) (arguments tool))
            <> [ name <> " :: [MCP.Field] -> Prelude.IO MCP.Result"
               , name <> " = MCP.call mcp'server " <> Text.show tool.name
               ]
        )

about :: Argument -> Text
about argument = "@" <> escaped argument.path <> "@ (" <> escaped argument.kind <> (if argument.isNeeded then ", needed" else "") <> ")" <> if Text.null (Text.strip argument.description) then "" else ": " <> quoted argument.description

quoted :: Text -> Text
quoted text = "\\\"" <> escaped (Text.strip text) <> "\\\""

-- | Without what Haddock would make something of.
escaped :: Text -> Text
escaped = Text.concatMap \character -> if character `elem` ("\\/'`\"@<>*#=[]_$" :: String) then Text.pack ['\\', character] else Text.singleton character

-- | A doc comment. No line of it can end it: each has its dashes.
commented :: [Text] -> [Text]
commented = zipWith (<>) ("-- | " : repeat "-- ") . concatMap (map (Text.map (\character -> if isControl character then ' ' else character)) . linesOf)
  where
    linesOf text = case Text.split (`elem` ("\n\r\f\v\x85\x2028\x2029" :: String)) (Text.replace "\r\n" "\n" text) of
        [] -> [""]
        found -> found
