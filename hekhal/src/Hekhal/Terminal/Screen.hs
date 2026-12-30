-- | The screen as the cells a terminal has, made of the layers of a view, and the bytes that take a terminal from one screen to the next: only the rows and the stretches of them that changed.
module Hekhal.Terminal.Screen (
    Glyph (..),
    Screen (..),
    Colors (..),
    compose,
    transition,
    select,
) where

import Data.ByteString.Builder (Builder, intDec, word8Dec)
import Data.List ((!?))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Word (Word8)

import Data.ByteString.Builder qualified as Builder
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding

import Hekhal.Internal.Width (characterWidth)
import Hekhal.View

-- | What is in a cell: the characters of one glyph, a base with the marks that combine with it, or the right half of a wide one.
data Glyph = Glyph {cluster :: Text, style :: Style} | Covered
    deriving (Eq, Show)

-- | What the terminal shows: the glyph at each place.
data Screen = Screen {width :: Int, height :: Int, rows :: [[Glyph]]}
    deriving (Eq, Show)

blank :: Glyph
blank = Glyph " " plainStyle

-- | The screen with the layers over each other, the first lowest, clipped to it.
compose :: Int -> Int -> [Layer] -> Screen
compose width height layers = Screen width height [rowAt y | y <- [0 .. height - 1]]
  where
    rowAt y = foldl (paint width) (replicate width blank) [(layer.rectangle.left, glyphs layer.rectangle.width spans) | layer <- layers, i <- [y - layer.rectangle.top], i >= 0, i < layer.rectangle.height, spans <- take 1 (drop i layer.content)]

glyphs :: Int -> [Span] -> [Glyph]
glyphs width spans = fit width (reverse (foldl add [] [(s.style, c) | s <- spans, c <- Text.unpack s.text]))
  where
    add built (style, c) = case (characterWidth (shown c), built) of
        (0, Covered : Glyph base s : earlier) -> Covered : Glyph (Text.snoc base c) s : earlier
        (0, Glyph base s : earlier) -> Glyph (Text.snoc base c) s : earlier
        (0, _) -> built
        (2, _) -> Covered : Glyph (Text.singleton (shown c)) style : built
        _ -> Glyph (Text.singleton (shown c)) style : built
    fit n = \case
        _ | n <= 0 -> []
        g@(Glyph _ s) : Covered : rest -> if n >= 2 then g : Covered : fit (n - 2) rest else [Glyph " " s]
        g : rest -> g : fit (n - 1) rest
        [] -> []

shown :: Char -> Char
shown c
    | c == '\t' || c == '\r' = ' '
    | c < ' ' || (c >= '\DEL' && c < '\xA0') = '\xFFFD'
    | otherwise = c

paint :: Int -> [Glyph] -> (Int, [Glyph]) -> [Glyph]
paint width row (left, new)
    | at >= width || null kept = row
    | otherwise = repairedBefore (take at row) <> kept <> repairedAfter (drop (at + length kept) row)
  where
    at = max 0 left
    cutLeft = drop (negate (min 0 left)) new
    kept = blankHalves (take (width - at) cutLeft) (take 1 (drop (width - at) cutLeft))
    blankHalves cells after = case (cells, after) of
        (Covered : rest, _) | negate (min 0 left) > 0 -> blank : blankHalves rest after
        (_, [Covered]) | not (null cells) -> init cells <> [blank]
        _ -> cells
    repairedBefore before = case (before, drop at row) of
        (_ : _, Covered : _) -> init before <> [blank]
        _ -> before
    repairedAfter after = case after of
        Covered : rest -> blank : rest
        _ -> after

-- | What colours the terminal can show: all of them, or the 256 of the old palette.
data Colors = TrueColor | Palette256

-- | The control sequence that sets a style, from none.
select :: Colors -> Style -> Builder
select colors style = "\ESC[0" <> foldMap (\(on, codes) -> if on then codes else mempty) attributes <> "m"
  where
    attributes =
        [ (style.bold, ";1")
        , (style.italic, ";3")
        , (style.underline, ";4")
        , (style.struck, ";9")
        , (style.inverse, ";7")
        , (isJust style.foreground, ";38;" <> maybe mempty (colorCode colors) style.foreground)
        , (isJust style.background, ";48;" <> maybe mempty (colorCode colors) style.background)
        , (style.dim && not style.reversed, ";38;" <> grey 0xbb)
        , (style.code && not style.reversed, ";34")
        , (style.shaded && not style.reversed, ";48;" <> grey 0x44)
        , (style.reversed, ";30;47")
        ]
    colorCode palette = \case
        Indexed index -> "5;" <> word8Dec index
        RGB red green blue -> case palette of
            TrueColor -> "2;" <> word8Dec red <> ";" <> word8Dec green <> ";" <> word8Dec blue
            Palette256 -> "5;" <> intDec (nearestIndex red green blue)
    grey v = case colors of
        TrueColor -> "2;" <> intDec v <> ";" <> intDec v <> ";" <> intDec v
        Palette256 -> "5;" <> intDec (232 + max 0 (min 23 ((v - 8) `div` 10)))

-- | The bytes that take a terminal showing the screen before, or nothing known if there is none, to the screen after, with its cursor: a place, or none. They are one update, which a terminal that has synchronized output shows at once.
transition :: Colors -> Maybe Screen -> Maybe (Int, Int) -> CursorLook -> Screen -> Maybe (Int, Int) -> CursorLook -> Maybe Builder
transition colors before beforeCursor beforeLook after cursor look
    | Just after == before && beforeCursor == cursor && beforeLook == look = Nothing
    | otherwise = Just ("\ESC[?2026h\ESC[?25l" <> clearing <> foldMap id (zipWith3 rowUpdate [0 ..] known after.rows) <> "\ESC[0m" <> placing <> "\ESC[?2026l")
  where
    sameSize = fmap (\b -> (b.width, b.height)) before == Just (after.width, after.height)
    clearing = if sameSize then mempty else "\ESC[0m\ESC[2J"
    known = case before of
        Just b | sameSize -> map Just b.rows
        _ -> repeat Nothing
    placing = case cursor of
        Just (x, y) -> "\ESC[" <> intDec (y + 1) <> ";" <> intDec (x + 1) <> "H\ESC[" <> intDec (fromEnum look.shape * 2 + (if look.blinking then 1 else 2)) <> " q\ESC[?25h"
        Nothing -> mempty
    rowUpdate :: Int -> Maybe [Glyph] -> [Glyph] -> Builder
    rowUpdate y old new = case old of
        Just o | o == new -> mempty
        _ -> let (first, final) = changed old new in "\ESC[" <> intDec (y + 1) <> ";" <> intDec (first + 1) <> "H" <> run colors (drop first (take (final + 1) new))
    changed old new = (widenLeft first, widenRight final)
      where
        pairs = zip3 [0 :: Int ..] new (maybe (repeat Nothing) (map Just) old)
        differing = [i | (i, n, o) <- pairs, Just n /= o]
        first = minimum (length new : differing)
        final = maximum (0 : differing)
        widenLeft i = if i > 0 && new !? i == Just Covered then i - 1 else i
        widenRight i = if new !? (i + 1) == Just Covered then i + 1 else i

run :: Colors -> [Glyph] -> Builder
run colors = go Nothing
  where
    go _ [] = mempty
    go current (Covered : rest) = go current rest
    go current (Glyph c s : rest) = (if current == Just s then mempty else select colors s) <> Builder.byteString (Text.Encoding.encodeUtf8 c) <> go (Just s) rest

nearestIndex :: Word8 -> Word8 -> Word8 -> Int
nearestIndex red green blue = 16 + 36 * level red + 6 * level green + level blue
  where
    level v = (fromIntegral v * 5 + 127) `div` 255
