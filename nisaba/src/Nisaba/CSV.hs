-- | Comma-separated values, by RFC 4180.
module Nisaba.CSV (parse) where

import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Bifunctor (first)
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- | The rows as an array of objects of strings, named by the first row, with the character between the cells. Empty lines are no rows. A row may lack its last cells, and has no keys for them.
parse :: Char -> Text -> Either Text Value
parse separator text =
    rowsFrom separator 1 text >>= \case
        [] -> Right (Aeson.toJSON ([] :: [Value]))
        (line, header) : rows -> case header List.\\ List.nub header of
            repeated : _ -> Left (at line ("two columns are named \"" <> repeated <> "\""))
            [] -> Aeson.toJSON <$> traverse (object header) rows
  where
    object header (line, cells)
        | length cells > length header = Left (at line (count cells <> " cells under " <> count header <> " columns"))
        | otherwise = Right (Aeson.object (zip (map Key.fromText header) (map Aeson.String cells)))
    count = Text.pack . show . length

at :: Int -> Text -> Text
at line message = "line " <> Text.pack (show line) <> ": " <> message

-- | The rows from that line on, each with the line it starts at.
rowsFrom :: Char -> Int -> Text -> Either Text [(Int, [Text])]
rowsFrom separator line text
    | Text.null text = Right []
    | Just rest <- lineBreak text = rowsFrom separator (line + 1) rest
    | otherwise = do
        (cells, next, rest) <- cellsFrom separator line text
        ((line, cells) :) <$> rowsFrom separator next rest

-- | The cells up to the row's end, the line after it and what is left.
cellsFrom :: Char -> Int -> Text -> Either Text ([Text], Int, Text)
cellsFrom separator line text = do
    (cell, rest) <- maybe (Right (Text.break endsCell text)) quoted (Text.stripPrefix "\"" text)
    let here = line + Text.count "\n" cell
    if
        | Text.null rest -> Right ([cell], here, rest)
        | Just next <- lineBreak rest -> Right ([cell], here + 1, next)
        | Just next <- Text.stripPrefix (Text.singleton separator) rest -> (\(cells, end, left) -> (cell : cells, end, left)) <$> cellsFrom separator here next
        | otherwise -> Left (at here "text after a cell's closing quote")
  where
    endsCell character = character == separator || character == '\n' || character == '\r'
    quoted inside = maybe (Left (at line "a quote that isn't closed")) (Right . first Text.concat) (untilQuote inside)
    untilQuote inside = case Text.breakOn "\"" inside of
        (_, "") -> Nothing
        (piece, closed)
            | Just more <- Text.stripPrefix "\"\"" closed -> first ([piece, "\""] <>) <$> untilQuote more
            | otherwise -> Just ([piece], Text.drop 1 closed)

-- | What follows the line break that the text starts with.
lineBreak :: Text -> Maybe Text
lineBreak text = case Text.uncons text of
    Just ('\n', rest) -> Just rest
    Just ('\r', rest) -> Just (fromMaybe rest (Text.stripPrefix "\n" rest))
    _ -> Nothing
