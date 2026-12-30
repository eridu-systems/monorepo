{-# LANGUAGE Trustworthy #-}

-- | What the first bytes of a picture say of it, without decoding it.
module Dub.Picture (
    Header (..),
    headerOf,
) where

import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)

-- | A picture's media type and its size in pixels.
data Header = Header {mediaType :: Text, width :: Int, height :: Int}
    deriving (Eq, Show)

-- | The header of a PNG, JPEG, GIF or WebP file, by its bytes and never its name. An animation is as large as its canvas or its first frame, whichever is larger.
headerOf :: ByteString -> Maybe Header
headerOf bytes
    | "\x89PNG\r\n\x1a\n" `ByteString.isPrefixOf` bytes = sized "image/png" ((,) <$> bigEndian 4 16 bytes <*> bigEndian 4 20 bytes)
    | "\xff\xd8\xff" `ByteString.isPrefixOf` bytes = sized "image/jpeg" (jpegSize (ByteString.drop 2 bytes))
    | any (`ByteString.isPrefixOf` bytes) ["GIF87a", "GIF89a"] = sized "image/gif" (gifSize bytes)
    | "RIFF" `ByteString.isPrefixOf` bytes && slice 8 4 bytes == "WEBP" = sized "image/webp" (webpSize bytes)
    | otherwise = Nothing
  where
    sized mediaType size = case size of
        Just (width, height) | width > 0 && height > 0 -> Just Header{mediaType, width, height}
        _ -> Nothing

-- | The size in the first start-of-frame segment.
jpegSize :: ByteString -> Maybe (Int, Int)
jpegSize segments = do
    marker <- segments ByteString.!? 1
    if
        | ByteString.take 1 segments /= "\xff" -> Nothing
        | marker == 0xff -> jpegSize (ByteString.drop 1 segments)
        | marker >= 0xc0 && marker <= 0xcf && marker `notElem` [0xc4, 0xc8, 0xcc] -> (,) <$> bigEndian 2 7 segments <*> bigEndian 2 5 segments
        | otherwise -> bigEndian 2 2 segments >>= \size -> jpegSize (ByteString.drop (2 + size) segments)

gifSize :: ByteString -> Maybe (Int, Int)
gifSize bytes = do
    flags <- bytes ByteString.!? 10
    (width, height) <- (,) <$> littleEndian 2 6 bytes <*> littleEndian 2 8 bytes
    let palette = if testBit flags 7 then 3 * 2 ^ ((flags .&. 7) + 1) else 0
    (frameWidth, frameHeight) <- firstFrame (ByteString.drop (13 + palette) bytes)
    pure (max width frameWidth, max height frameHeight)
  where
    firstFrame blocks =
        ByteString.uncons blocks >>= \case
            (0x2c, frame) -> (,) <$> littleEndian 2 4 frame <*> littleEndian 2 6 frame
            (0x21, extension) -> firstFrame (afterParts (ByteString.drop 1 extension))
            _ -> Nothing
    afterParts parts = case ByteString.uncons parts of
        Just (size, rest) | size > 0 -> afterParts (ByteString.drop (fromIntegral size) rest)
        _ -> ByteString.drop 1 parts

webpSize :: ByteString -> Maybe (Int, Int)
webpSize bytes = case slice 12 4 bytes of
    "VP8 " -> (,) <$> (low14 <$> littleEndian 2 26 bytes) <*> (low14 <$> littleEndian 2 28 bytes)
    "VP8L" -> (\packed -> (low14 packed + 1, low14 (packed `shiftR` 14) + 1)) <$> littleEndian 4 21 bytes
    "VP8X" -> (\width height -> (width + 1, height + 1)) <$> littleEndian 3 24 bytes <*> littleEndian 3 27 bytes
    _ -> Nothing
  where
    low14 = (.&. 0x3fff)

-- | The number that as many bytes write from the offset on, if they are there.
bigEndian, littleEndian :: Int -> Int -> ByteString -> Maybe Int
bigEndian count offset bytes
    | ByteString.length digits == count = Just (ByteString.foldl' (\total byte -> total `shiftL` 8 .|. fromIntegral byte) 0 digits)
    | otherwise = Nothing
  where
    digits = slice offset count bytes
littleEndian count offset = bigEndian count 0 . ByteString.reverse . slice offset count

slice :: Int -> Int -> ByteString -> ByteString
slice offset count = ByteString.take count . ByteString.drop offset
