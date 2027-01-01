-- | The syntax of a shell pattern, taken apart: what "Replumb.Files" expands.
module Replumb.Internal.Glob (
    Component (..),
    Token (..),
    alternatives,
    components,
    ignoringCase,
    matches,
    reachesHidden,
) where

import Data.Char (toLower, toUpper)
import Data.List qualified as List

-- | One element of a pattern's component.
data Token
    = Exactly Char
    | AnyCharacter
    | AnyRun
    | -- | A bracket expression: whether it is negated, and its ranges (a single character is a range of one).
      OneOf Bool [(Char, Char)]
    deriving (Eq, Show)

-- | One component of a pattern, between slashes.
data Component
    = -- | @**@ on its own: any number of directories.
      AnyDepth
    | -- | A component with nothing to expand.
      Name String
    | Pattern [Token]
    deriving (Eq, Show)

-- | The patterns that a pattern's braces stand for, as a shell expands them before it globs: @a{b,c}d@ is @abd@ and @acd@, left to right, braces nested or in a row multiply. A brace pair with no comma at its top level, or with no closing brace, is literal, as is a quoted one.
alternatives :: String -> [String]
alternatives pattern = case opening "" pattern of
    Just (before, options, after) -> concat [alternatives (before <> option <> after) | option <- options]
    Nothing -> [pattern]
  where
    opening _ [] = Nothing
    opening seen ('\\' : character : rest) = opening (character : '\\' : seen) rest
    opening seen ('{' : rest)
        | Just (options, after) <- closing 0 "" [] rest = Just (reverse seen, options, after)
    opening seen (character : rest) = opening (character : seen) rest
    closing _ _ _ [] = Nothing
    closing depth current options ('\\' : character : rest) = closing depth (character : '\\' : current) options rest
    closing depth current options ('{' : rest) = closing (depth + 1 :: Int) ('{' : current) options rest
    closing 0 current options ('}' : rest) = case reverse current : options of
        [_] -> Nothing
        found -> Just (reverse found, rest)
    closing depth current options ('}' : rest) = closing (depth - 1) ('}' : current) options rest
    closing 0 current options (',' : rest) = closing 0 "" (reverse current : options) rest
    closing depth current options (character : rest) = closing depth (character : current) options rest

-- | The components of a pattern between its slashes; empty ones (a doubled or trailing slash) are dropped.
components :: String -> [Component]
components pattern = case break (== '/') pattern of
    (component, rest) -> [classify component | not (null component)] <> (if null rest then [] else components (drop 1 rest))
  where
    classify "**" = AnyDepth
    classify component = case tokens component of
        parsed | Just name <- traverse literal parsed -> Name name
        parsed -> Pattern parsed
    literal (Exactly character) = Just character
    literal _ = Nothing

tokens :: String -> [Token]
tokens [] = []
tokens ('\\' : character : rest) = Exactly character : tokens rest
tokens ('*' : rest) = AnyRun : tokens rest
tokens ('?' : rest) = AnyCharacter : tokens rest
tokens ('[' : rest) = case bracket negated body of
    Just (token, after) -> token : tokens after
    Nothing -> Exactly '[' : tokens rest
  where
    (negated, body) = case rest of
        negation : more | negation `elem` ['!', '^'] -> (True, more)
        _ -> (False, rest)
tokens (character : rest) = Exactly character : tokens rest

bracket :: Bool -> String -> Maybe (Token, String)
bracket negated (first : rest) = go [first] rest
  where
    go _ [] = Nothing
    go seen (']' : after) = Just (OneOf negated (ranges (reverse seen)), after)
    go seen (character : after) = go (character : seen) after
    ranges (from : '-' : to : more) = (from, to) : ranges more
    ranges (single : more) = (single, single) : ranges more
    ranges [] = []
bracket _ [] = Nothing

-- | The components, of which the last matches in any case if it is a pattern.
ignoringCase :: [Component] -> [Component]
ignoringCase [Pattern parsed] = [Pattern (map anyCase parsed)]
  where
    anyCase (Exactly character) | toLower character /= toUpper character = OneOf False [(cased, cased) | cased <- [toLower character, toUpper character]]
    anyCase token = token
ignoringCase (component : rest) = component : ignoringCase rest
ignoringCase [] = []

-- | Whether a name matches the tokens.
matches :: [Token] -> String -> Bool
matches (AnyRun : rest) name = any (matches rest) (List.tails name)
matches (AnyCharacter : rest) (_ : name) = matches rest name
matches (OneOf negated ranges : rest) (character : name) = any (\(from, to) -> from <= character && character <= to) ranges /= negated && matches rest name
matches (Exactly expected : rest) (character : name) = expected == character && matches rest name
matches [] [] = True
matches _ _ = False

-- | Whether a pattern may match a name that starts with a dot: only one that starts with a dot itself.
reachesHidden :: [Token] -> Bool
reachesHidden (Exactly '.' : _) = True
reachesHidden _ = False
