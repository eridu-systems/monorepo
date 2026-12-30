-- | What an API takes of a picture.
module Merkavah.Inference.Picture (fits, longest, heaviest, sizeOf) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString

-- | Whether a request may have the picture, however many others it has.
fits :: ByteString -> Bool
fits bytes = ByteString.length bytes <= heaviest && maybe False (\(width, height) -> all (\side -> side > 0 && side <= longest) [width, height]) (sizeOf bytes)

-- | The most pixels that a side may have where a request has more than 20 pictures: https://platform.claude.com/docs/en/build-with-claude/vision#request-limits. No Claude sees more than 2,576 of them.
longest :: Int
longest = 3000

-- | The most bytes.
heaviest :: Int
heaviest = 5_000_000

-- | The width and height that a PNG, JPEG, GIF or WebP says it has.
sizeOf :: ByteString -> Maybe (Int, Int)
sizeOf bytes
    | "\x89PNG\r\n\x1a\n" `ByteString.isPrefixOf` bytes = Just (big (slice 16 4 bytes), big (slice 20 4 bytes))
    | "GIF8" `ByteString.isPrefixOf` bytes = Just (little (slice 6 2 bytes), little (slice 8 2 bytes))
    | "\xff\xd8" `ByteString.isPrefixOf` bytes = inJPEG (ByteString.drop 2 bytes)
    | "RIFF" `ByteString.isPrefixOf` bytes = case slice 8 8 bytes of
        "WEBPVP8 " -> Just (little (slice 26 2 bytes) .&. 0x3fff, little (slice 28 2 bytes) .&. 0x3fff)
        "WEBPVP8L" -> let sides = little (slice 21 4 bytes) in Just (sides .&. 0x3fff + 1, sides `shiftR` 14 .&. 0x3fff + 1)
        "WEBPVP8X" -> Just (little (slice 24 3 bytes) + 1, little (slice 27 3 bytes) + 1)
        _ -> Nothing
    | otherwise = Nothing

-- | The size in the first segment that begins a frame.
inJPEG :: ByteString -> Maybe (Int, Int)
inJPEG bytes = do
    (0xff, after) <- ByteString.uncons bytes
    (marker, segment) <- ByteString.uncons (ByteString.dropWhile (== 0xff) after)
    if marker >= 0xc0 && marker <= 0xcf && marker `notElem` [0xc4, 0xc8, 0xcc]
        then Just (big (slice 5 2 segment), big (slice 3 2 segment))
        else inJPEG (ByteString.drop (big (slice 0 2 segment)) segment)

slice :: Int -> Int -> ByteString -> ByteString
slice start count = ByteString.take count . ByteString.drop start

big, little :: ByteString -> Int
big = ByteString.foldl' (\before byte -> before * 256 + fromIntegral byte) 0
little = ByteString.foldr (\byte after -> after * 256 + fromIntegral byte) 0
