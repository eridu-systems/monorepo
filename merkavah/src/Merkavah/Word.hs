-- | The short names that events have where people and models read them.
module Merkavah.Word (word, isDeferred, has, mayHave, isWordIn, isNamedIn) where

import Data.Bits (shiftR)
import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read (hexadecimal)
import Kushim (Ref (..), SQLData (..), Where (..))

-- | Whether the words are in the text, however they are spaced and capitalised.
has :: Text -> Text -> Bool
has words' text = plain words' `Text.isInfixOf` plain text
  where
    plain = Text.toCaseFold . Text.unwords . Text.words

-- | Whether a message can wait until whoever hears it is awake anyway: it begins with a dot, but not with "...".
isDeferred :: Text -> Bool
isDeferred text = Text.length (Text.takeWhile (== '.') (Text.stripStart text)) == 1

-- | The events that 'has' may find the words in, which SQLite finds faster.
mayHave :: Text -> Where
mayHave words' = foldMap (\piece -> Where "body LIKE ?" [SQLText ("%" <> piece <> "%")]) (filter (not . Text.null) (Text.split (\character -> not (isAscii character && isAlphaNum character)) words'))

-- | 'isWordIn' for the name of an agent, whose hyphens can be spaces.
isNamedIn :: Text -> Text -> Bool
isNamedIn name text = spaced name `isWordIn` spaced text
  where
    spaced = Text.replace "-" " "

-- | Whether the name is in the text and no part of a longer word.
isWordIn :: Text -> Text -> Bool
isWordIn name text = or [ends (Text.takeEnd 1 before) && ends (Text.take 1 (Text.drop (Text.length name) found)) | (before, found) <- Text.breakOnAll (Text.toCaseFold name) (Text.toCaseFold text)]
  where
    ends = not . Text.any isAlphaNum

-- | The first 16 bits of the ref as a word one can say, a proquint: @lusab@.
word :: Ref -> Text
word (Ref hash) = case hexadecimal (Text.take 4 hash) of
    Right (number, _) -> Text.pack (zipWith (letter number) [12, 10, 6, 4, 0] ["bdfghjklmnprstvz", "aiou", "bdfghjklmnprstvz", "aiou", "bdfghjklmnprstvz"])
    Left _ -> hash
  where
    letter :: Int -> Int -> String -> Char
    letter number bits letters = letters !! ((number `shiftR` bits) `mod` length letters)
