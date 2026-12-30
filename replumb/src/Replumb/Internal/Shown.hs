-- | What 'show' says of a value, laid out for a reader. Nothing is known of the value but that text, which is taken apart by its brackets, commas and literals.
module Replumb.Internal.Shown (readable) where

import Control.Monad qualified as Monad
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Char qualified as Char
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Text.Read qualified as Read

-- | A string literal's characters are given as they are, and what is wider than 80 columns, or has a string of several lines, has a line for each field and element. Text that has lines already, or that isn't written as Haskell, stays as it is.
readable :: String -> Text
readable shown
    | '\n' `elem` shown = Text.pack shown
    | Just (parts, "") <- pieces shown = laid 0 parts
    | otherwise = Text.pack shown

data Piece = Word Text | Literal Text | Group Char (NonEmpty [Piece]) Char

-- The pieces up to a comma, a closing bracket or the end, and what follows them.
pieces :: String -> Maybe ([Piece], String)
pieces text = case text of
    [] -> Just ([], [])
    character : rest
        | character `elem` (",)]}" :: String) -> Just ([], text)
        | Just close <- lookup character [('(', ')'), ('[', ']'), ('{', '}')] -> do
            (inside, after) <- items rest
            (closing, later) <- List.uncons after
            Monad.guard (closing == close)
            followedBy (Group character inside close) later
        | character == '"' -> do
            (literal, later) <- untilQuote rest
            contents <- if '\\' `elem` literal then Read.readMaybe ('"' : literal <> "\"") else Just literal
            followedBy (Literal ("\"" <> printable contents <> "\"")) later
        | character == '\'', [(literal, later)] <- reads text -> followedBy (Word (Text.pack (show (literal :: Char)))) later
        | isIdentifier character -> let (word, later) = span isIdentifier text in followedBy (Word (Text.pack word)) later
        | otherwise -> followedBy (Word (Text.singleton character)) rest
  where
    followedBy piece later = Bifunctor.first (piece :) <$> pieces later
    isIdentifier character = Char.isAlphaNum character || character `elem` ("_'" :: String)

items :: String -> Maybe (NonEmpty [Piece], String)
items text =
    pieces text >>= \case
        (first, ',' : rest) -> Bifunctor.first (NonEmpty.cons first) <$> items rest
        (only, rest) -> Just (only :| [], rest)

-- What is in the literal, as it is written, and what follows its closing quote.
untilQuote :: String -> Maybe (String, String)
untilQuote = \case
    '\\' : escaped : rest -> Bifunctor.first (('\\' :) . (escaped :)) <$> untilQuote rest
    '"' : rest -> Just ([], rest)
    character : rest -> Bifunctor.first (character :) <$> untilQuote rest
    [] -> Nothing

-- The characters, those that a terminal would act on still escaped. A ByteString shows its bytes as characters, so what is UTF-8 as bytes is taken as bytes.
printable :: String -> Text
printable contents = Text.concatMap visible (if all (< '\256') contents then either (const (Text.pack contents)) id (Text.Encoding.decodeUtf8' (ByteString.Char8.pack contents)) else Text.pack contents)
  where
    visible character
        | Char.isPrint character || character `elem` ("\n\t" :: String) = Text.singleton character
        | otherwise = Text.pack (Char.showLitChar character "")

flat :: [Piece] -> Text
flat = foldMap \case
    Word text -> text
    Literal text -> text
    Group open inside close -> Text.singleton open <> Text.intercalate "," (flat <$> NonEmpty.toList inside) <> Text.singleton close

laid :: Int -> [Piece] -> Text
laid indent parts
    | fits parts = Text.strip (flat parts)
    | otherwise = Text.strip (mconcat (zipWith3 part (True : repeat False) parts (drop 1 (map isBroken parts) <> [False])))
  where
    fits these = let text = flat these in indent + Text.length text <= 80 && not (Text.any (== '\n') text)
    isBroken = \case
        group@Group{} -> not (fits [group])
        _ -> False
    part isFirst piece beforeBroken = case piece of
        Word " " | beforeBroken -> ""
        Word text -> text
        Literal text -> Text.replace "\n" (line (indent + 2)) text
        Group open inside close
            | not (isBroken piece) -> flat [piece]
            | otherwise ->
                let inner = if isFirst then indent else indent + 2
                 in (if isFirst then "" else line inner) <> Text.singleton open <> " " <> Text.intercalate (line inner <> ", ") (laid (inner + 2) <$> NonEmpty.toList inside) <> line inner <> Text.singleton close
    line column = "\n" <> Text.replicate column " "
