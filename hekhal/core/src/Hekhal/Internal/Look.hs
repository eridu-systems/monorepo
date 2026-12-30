-- | How a window looks.
module Hekhal.Internal.Look (
    Look (..),
    Metal (..),
    Color (..),
    light,
    dark,
    colorOf,
    afloat,
) where

import Data.Bits (shiftR)
import Data.List ((!?))
import Data.Maybe (fromMaybe)
import Data.Word (Word32, Word8)
import Hekhal.Scene (Ink (..))

-- | The fonts are a directory ("Hekhal.Internal.Shape"), the one that the text was laid out with. The metal is what floats over the text. What is new in a text shines for so many seconds.
data Look = Look {fonts :: FilePath, metal :: Metal, foreground :: Color, background :: Color, muted :: Color, accent :: Color, palette :: [Color], dries :: Double}
    deriving (Eq, Show)

data Metal = Mercury | Pewter
    deriving (Eq, Show)

data Color = Color {red :: Word8, green :: Word8, blue :: Word8}
    deriving (Eq, Show)

-- | Black on white and white on black, with a directory of fonts.
light, dark :: FilePath -> Look
light fonts =
    Look
        { fonts
        , metal = Mercury
        , foreground = hex 0x000000
        , background = hex 0xfffefc
        , muted = hex 0x5c5c5c
        , accent = hex 0x1a5fd0
        , palette = map hex [0x000000, 0xc8200f, 0x007a35, 0x8a6d00, 0x1f5fbf, 0x7a4fd0, 0x007a7a, 0xbbbbbb, 0x5c5c5c, 0xc8200f, 0x007a35, 0x8a6d00, 0x1f5fbf, 0x7a4fd0, 0x007a7a, 0xffffff]
        , dries = 0.15
        }
dark fonts =
    Look
        { fonts
        , metal = Pewter
        , foreground = hex 0xffffff
        , background = hex 0x000000
        , muted = hex 0xbbbbbb
        , accent = hex 0xeedd33
        , palette = map hex [0x000000, 0xff5544, 0x00dd66, 0xeedd33, 0x77aaff, 0xbb99ff, 0x00bdbd, 0xbbbbbb, 0x888888, 0xff5544, 0x00dd66, 0xeedd33, 0x77aaff, 0xbb99ff, 0x00bdbd, 0xffffff]
        , dries = 0.15
        }

-- | How what is written on what floats looks.
afloat :: Look -> Look
afloat look = case look.metal of
    Mercury -> look{foreground = hex 0xffffff, background = hex 0x3a3c3e, muted = hex 0xbbbbbb}
    Pewter -> look{foreground = hex 0x000000, background = hex 0xc6cacd, muted = hex 0x5c5c5c}

hex :: Word32 -> Color
hex number = Color (channel 16) (channel 8) (channel 0)
  where
    channel by = fromIntegral (number `shiftR` by)

-- | Of the 256 colours that programs know by number, the first 16 are the look's, and the others a cube and a ramp of greys, as in xterm.
colorOf :: Look -> Ink -> Color
colorOf look = \case
    Foreground -> look.foreground
    Background -> look.background
    Muted -> look.muted
    Accent -> look.accent
    RGB red green blue -> Color red green blue
    Indexed index
        | index < 16 -> fromMaybe look.foreground (look.palette !? fromIntegral index)
        | index >= 232 -> let grey = 8 + 10 * (index - 232) in Color grey grey grey
        | otherwise -> let level step = if step == 0 then 0 else 55 + 40 * step; at = index - 16 in Color (level (at `div` 36)) (level (at `div` 6 `mod` 6)) (level (at `mod` 6))
