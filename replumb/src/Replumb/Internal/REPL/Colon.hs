{-# LANGUAGE Trustworthy #-}

-- | The GHCi commands that input may hold, a line that starts with a colon: what each is in this REPL, and why a command that isn't here isn't.
module Replumb.Internal.REPL.Colon (
    Command (..),
    isCommand,
    parse,
) where

import Data.Char qualified as Char
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Internal.REPL.Extensions qualified as Extensions
import Replumb.Message qualified as Message

-- | What a command is: a statement that does it (@typeOf "map"@, @unscope@ for @:module -M@, @enable@ and @disable@ for @:set@ and @:unset@, @load@ and @reload@ for @:load@ and @:reload@), or the imports of @:module +M@.
data Command
    = Query Text
    | AddImports [Text]
    deriving (Eq, Show)

-- | Whether an item of input is a command: it starts with a colon and a letter, or the colon of @:!@ and @:?@. A line that starts with a constructor operator (@:|@) is code.
isCommand :: Text -> Bool
isCommand input = case Text.unpack (Text.take 2 input) of
    [':', character] -> Char.isAlpha character || character `elem` ("!?" :: String)
    _ -> False

-- | The command that an item of input says, or why it isn't one that this REPL has.
parse :: Text -> Either Text Command
parse input = case Map.lookup name supported of
    Just command -> command (Text.strip rest)
    Nothing -> Left (maybe (Message.commandUnknown name (Map.keys supported)) (Message.commandAbsent name) (Map.lookup name absent))
  where
    (name, rest) = splitName (Text.drop 1 input)

splitName :: Text -> (Text, Text)
splitName text = case Text.uncons text of
    Just (symbol, later) | not (Char.isAlpha symbol) -> (Text.singleton symbol, later)
    _ ->
        let (letters, later) = Text.span Char.isAlpha text
         in case Text.uncons later of
                Just ('!', rest) -> (letters <> "!", rest)
                _ -> (letters, later)

supported :: Map.Map Text (Text -> Either Text Command)
supported =
    Map.fromList
        ( [(name, typed) | name <- ["t", "type"]]
            <> [(name, asking "kindOf" ":kind TYPE") | name <- ["k", "kind"]]
            <> [("instances", asking "instancesOf" ":instances TYPE")]
            <> [(name, naming "docOf" ":info NAME") | name <- ["i", "info", "doc", "browse"]]
            <> [(name, naming "docOfEveryInstance" ":info! NAME") | name <- ["i!", "info!"]]
            <> [(name, modules) | name <- ["m", "module"]]
            <> [("set", extensions Extensions.Enable ":set -XEXTENSION"), ("unset", extensions Extensions.Disable ":unset -XEXTENSION")]
            <> [(name, loading) | name <- ["l", "load"]]
            <> [(name, reloading) | name <- ["r", "reload"]]
            <> [("show", shown)]
        )

absent :: Map.Map Text Text
absent = Map.fromList [(name, reason) | (names, reason) <- Message.absentCommands, name <- names]

quoted :: Text -> Text
quoted = Text.pack . show . Text.unpack

asking :: Text -> Text -> Text -> Either Text Command
asking function usage argument
    | Text.null argument = Left (Message.commandUsage usage)
    | otherwise = Right (Query (function <> " " <> quoted argument))

naming :: Text -> Text -> Text -> Either Text Command
naming function usage argument
    | "'" `Text.isPrefixOf` argument = Right (Query (function <> " " <> argument))
    | otherwise = asking function usage argument

typed :: Text -> Either Text Command
typed argument = case Text.stripPrefix "+d" argument of
    Just expression | startsArgument expression -> asking "defaultedTypeOf" usage (Text.strip expression)
    _ -> asking "typeOf" usage argument
  where
    usage = ":type [+d] EXPRESSION"
    startsArgument expression = Text.null expression || Char.isSpace (Text.head expression)

modules :: Text -> Either Text Command
modules argument = case Text.uncons argument of
    Just ('+', names) | not (null (Text.words names)) -> Right (AddImports (Text.words names))
    Just ('-', names) | not (null (Text.words names)) -> Right (Query (Text.intercalate " >> " ["unscope (Replumb.Haskell.Name (Just Replumb.Haskell.Modules) " <> quoted name <> ")" | name <- Text.words names]))
    _ -> Left (Message.commandUsage ":module +MODULE… or :module -MODULE…")

loading :: Text -> Either Text Command
loading argument = case Text.words argument of
    [] -> Left (Message.commandUsage ":load FILE…")
    files -> Right (Query (Text.intercalate " >> " ["load " <> quoted file | file <- files]))

reloading :: Text -> Either Text Command
reloading argument
    | Text.null argument = Right (Query "reload")
    | otherwise = Left (Message.commandUsage ":reload")

extensions :: Extensions.Direction -> Text -> Text -> Either Text Command
extensions direction usage argument
    | null flags || not (all (Text.isPrefixOf "-X") flags) = Left (Message.commandUsage usage)
    | not (null unknown) = Left (Message.unknownFlags unknown)
    | otherwise = Right (Query (Text.intercalate " >> " [function toward <> " GHC.LanguageExtensions.Type." <> Text.pack (show extension) | (toward, extension) <- named]))
  where
    flags = Text.words argument
    parsed = [(flag, Extensions.named flag) | flag <- flags]
    unknown = [flag | (flag, Nothing) <- parsed]
    named = [(flipped flagDirection, extension) | (_, Just (flagDirection, extension)) <- parsed]
    flipped flagDirection = case (direction, flagDirection) of
        (Extensions.Disable, Extensions.Enable) -> Extensions.Disable
        (Extensions.Disable, Extensions.Disable) -> Extensions.Enable
        _ -> flagDirection
    function Extensions.Enable = "enable"
    function Extensions.Disable = "disable"

shown :: Text -> Either Text Command
shown argument
    | argument `elem` ["bindings", "imports"] = Right (Query argument)
    | otherwise = Left (Message.commandUsage ":show bindings or :show imports")
