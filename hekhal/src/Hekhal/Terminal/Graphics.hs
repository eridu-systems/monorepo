-- | Pictures in a terminal: the kitty graphics protocol, which keeps a picture sent once to show where wanted, scaled to a rectangle of cells, and sixel, which is pixels as they are. Neither is shown by every terminal; "Hekhal.Terminal" asks which are.
module Hekhal.Terminal.Graphics (
    Protocol (..),
    transmit,
    put,
    hide,
    visibleParts,
    displayed,
    sixel,
) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Builder (Builder, byteString, char7, intDec)
import Data.List (nub, sort)

import Hekhal.View

-- | How pictures are sent to the terminal.
data Protocol = Kitty | Sixel
    deriving (Eq, Show)

-- | Sends a picture to the terminal under a number, to be shown by 'put' as often as wanted, in chunks of 4096 characters of base64. Only kitty keeps pictures; sixel has them drawn where they are shown.
transmit :: Protocol -> Int -> Picture -> Builder
transmit Kitty number picture = chunks (Base64.encode bytes) True
  where
    (format, bytes) = case picture.content of
        RawPixels raw -> ("f=24,s=" <> intDec picture.pixelWidth <> ",v=" <> intDec picture.pixelHeight, raw)
        PngFile file -> ("f=100", file)
    control = "a=t," <> format <> ",i=" <> intDec number <> ",q=2"
    chunks encoded isFirst =
        let (now, later) = ByteString.splitAt 4096 encoded
            more = if ByteString.null later then "0" else "1"
            keys = (if isFirst then control <> "," else mempty) <> "m=" <> more
         in "\ESC_G" <> keys <> ";" <> byteString now <> "\ESC\\" <> (if ByteString.null later then mempty else chunks later False)
transmit Sixel _ _ = mempty

-- | Shows a picture sent under a number over its rectangle, with the cursor moved there first, as large as fits it with its shape kept: cells are about twice as high as wide, so it takes the rectangle's rows if it is no wider than the rectangle then, and else its columns.
put :: Protocol -> Int -> Placement -> Builder
put Kitty number placement = mconcat (zipWith piece [1 ..] (visibleParts placement))
  where
    whole = displayed placement
    picture = placement.picture
    piece :: Int -> Rectangle -> Builder
    piece index part =
        "\ESC["
            <> intDec (part.top + 1)
            <> ";"
            <> intDec (part.left + 1)
            <> "H\ESC_Ga=p,i="
            <> intDec number
            <> ",p="
            <> intDec index
            <> ",x="
            <> intDec (picture.pixelWidth * (part.left - whole.left) `div` max 1 whole.width)
            <> ",y="
            <> intDec (picture.pixelHeight * (part.top - whole.top) `div` max 1 whole.height)
            <> ",w="
            <> intDec (max 1 (picture.pixelWidth * part.width `div` max 1 whole.width))
            <> ",h="
            <> intDec (max 1 (picture.pixelHeight * part.height `div` max 1 whole.height))
            <> ",c="
            <> intDec part.width
            <> ",r="
            <> intDec part.height
            <> ",C=1,q=2\ESC\\"
put Sixel _ placement
    | visibleParts placement == [displayed placement] = "\ESC[" <> intDec (placement.rectangle.top + 1) <> ";" <> intDec (placement.rectangle.left + 1) <> "H" <> sixel placement.picture
    | otherwise = mempty

-- | The cells the picture takes: as large as fits its rectangle with its shape kept, taking its rows if it is no wider than the rectangle then, and else its columns.
displayed :: Placement -> Rectangle
displayed placement
    | columnsAtFullHeight <= rectangle.width = rectangle{width = max 1 columnsAtFullHeight}
    | otherwise = rectangle{height = max 1 (min rectangle.height (rectangle.width * picture.pixelHeight `div` max 1 (2 * picture.pixelWidth)))}
  where
    rectangle = placement.rectangle
    picture = placement.picture
    columnsAtFullHeight = rectangle.height * 2 * picture.pixelWidth `div` max 1 picture.pixelHeight

-- | The rectangles of the picture that show: what is in the clip, and under none of the rectangles above it. Rows of cells that have the same uncovered columns as the row before are one rectangle with it.
visibleParts :: Placement -> [Rectangle]
visibleParts placement = merge [] [(y, interval) | y <- [whole.top .. whole.top + whole.height - 1], inside y, interval <- uncovered y]
  where
    whole = displayed placement
    clip = placement.visibleIn
    inside y = y >= clip.top && y < clip.top + clip.height
    from = max whole.left clip.left
    to = min (whole.left + whole.width) (clip.left + clip.width)
    uncovered y = runs from (sort [(max from o.left, min to (o.left + o.width)) | o <- placement.above, y >= o.top, y < o.top + o.height, o.left < to, o.left + o.width > from])
    runs position covers = case covers of
        [] -> [(position, to - position) | position < to]
        (start, end) : rest -> [(position, start - position) | position < start] <> runs (max position end) rest
    merge built [] = reverse built
    merge built ((y, (x, w)) : rest) = case break (\r -> r.left == x && r.width == w && r.top + r.height == y) built of
        (before, r : after) -> merge (before <> (r{height = r.height + 1} : after)) rest
        _ -> merge (Rectangle x y w 1 : built) rest

-- | Takes down what 'put' showed under a number, and keeps what was sent.
hide :: Protocol -> Int -> Builder
hide Kitty number = "\ESC_Ga=d,d=i,i=" <> intDec number <> ",q=2\ESC\\"
hide Sixel _ = mempty

-- | The picture as sixel, in a palette of 64 colours, two bits of each of red, green and blue, of which it uses those it has. A PNG file isn't decoded, so it has none.
sixel :: Picture -> Builder
sixel picture = case picture.content of
    PngFile _ -> mempty
    RawPixels pixels -> sixelOf picture.pixelWidth picture.pixelHeight pixels

sixelOf :: Int -> Int -> ByteString -> Builder
sixelOf width height pixels = "\ESCPq\"1;1;" <> intDec width <> ";" <> intDec height <> palette <> foldMap band [0, 6 .. height - 1] <> "\ESC\\"
  where
    colorAt x y = case ByteString.unpack (ByteString.take 3 (ByteString.drop (3 * (y * width + x)) pixels)) of
        [r, g, b] -> fromIntegral (r `shiftR` 6) `shiftL` 4 .|. fromIntegral (g `shiftR` 6) `shiftL` 2 .|. fromIntegral (b `shiftR` 6) :: Int
        _ -> 0
    used = nub (sort [colorAt x y | y <- [0 .. height - 1], x <- [0 .. width - 1]])
    palette = foldMap define used
    define c = "#" <> intDec c <> ";2;" <> intDec (percent (c `shiftR` 4)) <> ";" <> intDec (percent ((c `shiftR` 2) .&. 3)) <> ";" <> intDec (percent (c .&. 3))
    percent level = level * 100 `div` 3
    band top = foldMap (colourInBand top) (colorsIn top) <> "-"
    colorsIn top = nub (sort [colorAt x y | y <- [top .. min (height - 1) (top + 5)], x <- [0 .. width - 1]])
    colourInBand top c = "#" <> intDec c <> runs [bitsAt top c x | x <- [0 .. width - 1]] <> "$"
    bitsAt top c x = foldr (\k acc -> acc `shiftL` 1 .|. (if top + k < height && colorAt x (top + k) == c then 1 else 0)) 0 [0 .. 5] :: Int
    runs [] = mempty
    runs (b : rest) =
        let (same, others) = span (== b) rest
            n = 1 + length same
         in (if n > 3 then "!" <> intDec n <> glyph b else mconcat (replicate n (glyph b))) <> runs others
    glyph b = char7 (toEnum (63 + b))
