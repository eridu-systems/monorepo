{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE NoOverloadedStrings #-}

-- | Haddock comments as plain text.
module Replumb.Internal.Completion.Haddock (summary, plain, withoutFields) where

import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.List (dropWhileEnd, intercalate, isPrefixOf)
import Data.Maybe qualified as Maybe
import Replumb.Internal.Completion.Lexer (isIdentStart)

-- | The first paragraph, on one line.
summary :: String -> String
summary =
    unwords
        . words
        . unquote
        . unmark
        . unlines
        . takeWhile (any (not . isSpace))
        . dropWhile (all isSpace)
        . lines

-- | The whole comment, its markup dropped as 'summary' drops it, except in the lines that haddock shows as code (the ones that start with @>@), which stay as written.
plain :: String -> String
plain = intercalate "\n" . map prose . lines
  where
    prose line
        | ">" `isPrefixOf` dropWhile isSpace line = line
        | otherwise = unquote (unmark line)

-- | A module header's comment without the fields that haddock lifts out of it (@Module@, @Copyright@, @License@, @Maintainer@ and so on), which GHC keeps in it: the label of a @Description@ field goes and its text stays.
withoutFields :: String -> String
withoutFields text = intercalate "\n" (descriptions <> rest)
  where
    (fields, rest) = fieldLines False (lines text)
    fieldLines continuing = \case
        line : more
            | all isSpace line -> keep line (fieldLines False more)
            | Maybe.isJust (field line) || continuing && any isSpace (take 1 line) -> keep line (fieldLines True more)
        remaining -> ([], remaining)
    keep line (others, after) = (line : others, after)
    descriptions = [strip value | line <- fields, Just ("Description", value) <- [field line]]
    field line = case break (== ':') (dropWhile isSpace line) of
        (label, ':' : value) | strip label `elem` ["Module", "Description", "Copyright", "License", "License-File", "Maintainer", "Stability", "Portability", "Safe Haskell", "Language", "Extensions"] -> Just (strip label, value)
        _ -> Nothing
    strip = dropWhileEnd isSpace . dropWhile isSpace

unmark :: String -> String
unmark text = case text of
    [] -> []
    '\\' : c : rest | c `elem` "()[]" -> unmark rest
    '\\' : rest@(c : _) | isAlpha c -> case span isAlpha rest of
        (_, '{' : argument) -> let (inside, after) = break (== '}') argument in unmark inside ++ unmark (drop 1 after)
        (command, after) -> command ++ unmark after
    '\\' : c : rest -> c : unmark rest
    '@' : rest -> unmark rest
    c : rest -> c : unmark rest

unquote :: String -> String
unquote = go ' '
  where
    go previous text = case text of
        [] -> []
        '\'' : rest
            | not (isAlphaNum previous)
            , (name@(c : _), '\'' : after) <- span linked rest
            , isIdentStart c ->
                name ++ go c after
        c : rest -> c : go c rest
    linked c = isAlphaNum c || c == '_' || c == '.'
