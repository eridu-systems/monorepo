-- | Text wrapped at spaces, keeping every character, for text being edited.
module Hekhal.Layout.Wrap (wrap) where

import Data.Text qualified as Text

import Hekhal.Cell (Cell (..), Layout, characterWidth)

-- | Rows as long as fit, broken after their last space, or before one that doesn't fit, if they have either, and at least a character long.
wrap :: Layout
wrap width line = go [Cell c (Just k) | (k, c) <- zip [0 ..] (Text.unpack line)]
  where
    go cells = case rest of
        [] -> [fitting]
        next : _
            | next.character == ' ' -> fitting : go rest
            | otherwise -> case breakAfterSpace fitting of
                Just (row, carried) -> row : go (carried <> rest)
                Nothing -> fitting : go rest
      where
        (fitting, rest) = splitFitting width cells
    breakAfterSpace cells = case span ((/= ' ') . (.character)) (reverse cells) of
        (_, []) -> Nothing
        (carried, row) -> Just (reverse row, reverse carried)

splitFitting :: Int -> [Cell] -> ([Cell], [Cell])
splitFitting width = go 0 []
  where
    go used taken = \case
        cell : more
            | null taken || used + characterWidth cell.character <= width ->
                go (used + characterWidth cell.character) (cell : taken) more
        more -> (reverse taken, more)
