-- | Decimal numbers as people write them.
module Nisaba.Internal.Number (decimal) where

import Data.Char qualified as Char
import Data.Scientific (Scientific)
import Data.Scientific qualified as Scientific
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Read qualified as Read

-- | The number that the whole text is: an optional sign, digits with a point anywhere among them, and an optional exponent.
decimal :: Text -> Maybe Scientific
decimal text = do
    let (sign, unsigned) = signed text
        (whole, afterWhole) = Text.span Char.isDigit unsigned
        (fraction, afterFraction) = maybe ("", afterWhole) (Text.span Char.isDigit) (Text.stripPrefix "." afterWhole)
    digits <- Read.readMaybe (Text.unpack (whole <> fraction))
    exponent' <- case Text.uncons afterFraction of
        Nothing -> Just 0
        Just (mark, power) | mark `elem` ['e', 'E'] -> let (powerSign, powerDigits) = signed power in (powerSign *) <$> natural powerDigits
        _ -> Nothing
    pure (Scientific.scientific (sign * digits) (exponent' - Text.length fraction))
  where
    signed :: (Num number) => Text -> (number, Text)
    signed unread = case Text.uncons unread of
        Just ('-', rest) -> (-1, rest)
        Just ('+', rest) -> (1, rest)
        _ -> (1, unread)
    natural digits
        | Text.all Char.isDigit digits && Text.length digits < 10 = Read.readMaybe (Text.unpack digits)
        | otherwise = Nothing
