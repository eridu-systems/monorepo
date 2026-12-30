-- | What a ref's part after the @#@ says, as in the W3C's Media Fragments and in text fragments: @t=10,20@, @xywh=percent:50,0,50,50@ and @:~:text=nine%20sacks@.
module Merkavah.Fragment (Fragment (..), Measure (..), Quote (..), fragmentIn, quoted) where

import Data.Char (isDigit, toLower)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Network.HTTP.Types (urlDecode)
import Text.Read (readMaybe)

data Fragment
    = -- | From one second to another, or to the end.
      During Double (Maybe Double)
    | -- | Where it begins, across and down, and how wide and high it is.
      Area Measure (Double, Double, Double, Double)
    | Quoted Quote
    deriving (Eq, Show)

data Measure = Pixels | Percent
    deriving (Eq, Show)

-- | Words of a text, or all from the first ones to the last. What is right before and after them only tells which are meant.
data Quote = Quote {before :: Maybe Text, from :: Text, to :: Maybe Text, after :: Maybe Text}
    deriving (Eq, Show)

fragmentIn :: Text -> Maybe Fragment
fragmentIn text
    | Just quote <- Text.stripPrefix ":~:text=" text = Quoted <$> quoteIn quote
    | Just stretch <- Text.stripPrefix "t=" text = duringIn (fromMaybe stretch (Text.stripPrefix "npt:" stretch))
    | Just area <- Text.stripPrefix "xywh=" text = case Text.breakOnEnd ":" area of
        ("percent:", numbers) -> areaIn Percent numbers
        (unit, numbers) | unit `elem` ["", "pixel:"] -> areaIn Pixels numbers
        _ -> Nothing
    | otherwise = Nothing

duringIn :: Text -> Maybe Fragment
duringIn text = case Text.splitOn "," text of
    [from] -> (`During` Nothing) <$> seconds from
    ["", to] -> 0 `until'` to
    [from, to] -> seconds from >>= (`until'` to)
    _ -> Nothing
  where
    from `until'` to = seconds to >>= \end -> if from < end then Just (During from (Just end)) else Nothing
    -- 83.5, 01:23.5 or 00:01:23.5
    seconds time = foldl (\sofar one -> sofar * 60 + one) 0 <$> traverse number (Text.splitOn ":" time)

areaIn :: Measure -> Text -> Maybe Fragment
areaIn measure text = case traverse number (Text.splitOn "," text) of
    Just [x, y, width, height] | width > 0 && height > 0 -> Just (Area measure (x, y, width, height))
    _ -> Nothing

number :: Text -> Maybe Double
number text = if Text.all (\character -> isDigit character || character == '.') text then readMaybe (Text.unpack text) else Nothing

quoteIn :: Text -> Maybe Quote
quoteIn text = case words' of
    [from] | isSome from -> Just Quote{before, from, to = Nothing, after}
    [from, to] | isSome from && isSome to -> Just Quote{before, from, to = Just to, after}
    _ -> Nothing
  where
    (before, rest) = case Text.splitOn "," text of
        first : others@(_ : _) | Just one <- Text.stripSuffix "-" first -> (Just (decoded one), others)
        parts -> (Nothing, parts)
    (after, words') = case reverse rest of
        final : others@(_ : _) | Just one <- Text.stripPrefix "-" final -> (Just (decoded one), map decoded (reverse others))
        _ -> (Nothing, map decoded rest)
    isSome = not . Text.null
    decoded = plain . decodeUtf8Lenient . urlDecode False . encodeUtf8

-- | The words as the text has them, if it does, however they are spaced and capitalised.
quoted :: Quote -> Text -> Maybe Text
quoted quote text =
    listToMaybe
        [ Text.take size (Text.drop (Text.length earlier) whole)
        | (earlier, found) <- Text.breakOnAll from (small whole)
        , all ((`Text.isSuffixOf` Text.stripEnd earlier) . small) quote.before
        , size <- case small <$> quote.to of
            Nothing -> [Text.length from]
            Just to -> [Text.length from + Text.length between + Text.length to | (between, _) <- Text.breakOnAll to (Text.drop (Text.length from) found)]
        , all ((`Text.isPrefixOf` Text.stripStart (Text.drop size found)) . small) quote.after
        ]
  where
    whole = plain text
    from = small quote.from
    -- a letter for a letter, so that a place in the one is that in the other
    small = Text.map toLower

plain :: Text -> Text
plain = Text.unwords . Text.words
