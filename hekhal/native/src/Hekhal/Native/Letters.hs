-- | Glyphs as pixels, each drawn by FreeType once and kept in the window's texture of letters until that is full, which empties it.
module Hekhal.Native.Letters (
    Letters,
    open,
    Row (times),
    inRow,
    draw,
    found,
    emptied,
) where

import Control.Exception (throwIO)
import Control.Monad (when)
import Data.Array (Array, (!))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Traversable (for)
import Data.Word (Word32, Word8)
import Foreign (ForeignPtr, Ptr, allocaArray, mallocForeignPtrArray, nullPtr, peekArray, pokeArray, withForeignPtr)
import Foreign.C (CDouble (..), CFloat, CInt (..), CString, CUInt (..), withCString)
import Hekhal.Internal.Look (Color (..))
import Hekhal.Internal.Shape (Font (..), Fonts (faces))
import Hekhal.Native.Window (Rectangle (..), Window)
import Hekhal.Native.Window qualified as Window

data Letters = Letters {faces :: Array Int (Ptr Face), kept :: IORef Kept}

data Face

-- | A glyph of a font at a size in pixels, some quarters of a pixel to the right.
data Letter = Letter {font :: Int, index :: Word32, size :: Double, quarters :: Int}
    deriving (Eq, Ord)

-- | Where a letter is in the texture, how its corner is from the pen, up positive, and whether it has colours of its own. Letters with nothing to draw are nothing.
data Place = Place {area :: Rectangle, right :: Int, up :: Int, coloured :: Bool}

-- | The letters stand in rows, from the left and from the top: where the next one goes, how high its row is so far, and how many times all were thrown away.
data Kept = Kept {places :: Map Letter (Maybe Place), column :: Int, row :: Int, tallest :: Int, times :: Int}

none :: Kept
none = Kept Map.empty 0 0 0 0

open :: Fonts -> IO Letters
open fonts = Letters <$> traverse load fonts.faces <*> newIORef none
  where
    load font = do
        face <- withCString font.file hekhal_letters_open
        when (face == nullPtr) (throwIO (userError (font.file <> " isn't a font that can be drawn")))
        pure face

-- | Letters that are drawn one after another, as the window has them, and how many times the texture had been full when they were found there.
data Row = Row {numbers :: ForeignPtr CFloat, count :: Int, times :: Int}

-- | Glyphs, each of a font and with the pen at a place in pixels, at a size in pixels.
inRow :: Letters -> Window -> Double -> [(Int, Word32, (Double, Int))] -> IO Row
inRow letters window size glyphs = do
    found' <- for glyphs \(font, index, (x, baseline)) ->
        let (whole, quarters) = (round (x * 4) :: Int) `divMod` 4
         in fmap (\place -> [place.area.left, place.area.top, place.area.width, place.area.height, whole + place.right, baseline - place.up, fromEnum place.coloured]) <$> placeOf letters window Letter{font, index, size, quarters}
    times <- emptied letters
    let all' = catMaybes found'
        count = length all'
    numbers <- mallocForeignPtrArray (7 * count)
    withForeignPtr numbers (`pokeArray` map fromIntegral (concat all'))
    pure Row{numbers, count, times}

draw :: Window -> Row -> Color -> IO ()
draw window letters color = withForeignPtr letters.numbers \numbers -> Window.write window numbers letters.count color

-- | Where a glyph of a font at a size in pixels is in the texture, with the pen at a place in pixels, and where its left top corner is, unless there is nothing to see or it has colours of its own.
found :: Letters -> Window -> Int -> Word32 -> Double -> Double -> Int -> IO (Maybe (Rectangle, Int, Int))
found letters window font index size x baseline = (>>= \place -> if place.coloured then Nothing else Just (place.area, whole + place.right, baseline - place.up)) <$> placeOf letters window Letter{font, index, size, quarters}
  where
    (whole, quarters) = (round (x * 4) :: Int) `divMod` 4

-- | How many times the texture was full.
emptied :: Letters -> IO Int
emptied letters = (.times) <$> readIORef letters.kept

placeOf :: Letters -> Window -> Letter -> IO (Maybe Place)
placeOf letters window letter = do
    kept <- readIORef letters.kept
    case Map.lookup letter kept.places of
        Just place -> pure place
        Nothing -> allocaArray 5 \box -> do
            pixels <- hekhal_letter (letters.faces ! letter.font) (fromIntegral letter.index) (realToFrac letter.size) (fromIntegral letter.quarters / 4) box
            if pixels == nullPtr
                then Nothing <$ writeIORef letters.kept kept{places = Map.insert letter Nothing kept.places}
                else do
                    [right, up, width, height, coloured] <- map fromIntegral <$> peekArray 5 box
                    let (area, kept') = put width height kept
                        place = Place{area, right, up, coloured = coloured /= 0}
                    when (width <= Window.lettersSize && height <= Window.lettersSize) (Window.keepLetter window area pixels)
                    hekhal_letter_free pixels
                    Just place <$ writeIORef letters.kept kept'{places = Map.insert letter (Just place) kept'.places}

-- | A place for a letter, a pixel from its neighbours.
put :: Int -> Int -> Kept -> (Rectangle, Kept)
put width height kept
    | kept.column > 0 && kept.column + width > Window.lettersSize = put width height kept{column = 0, row = kept.row + kept.tallest + 1, tallest = 0}
    | kept.row > 0 && kept.row + height > Window.lettersSize = put width height (Kept Map.empty 0 0 0 (kept.times + 1))
    | otherwise = (Rectangle kept.column kept.row width height, kept{column = kept.column + width + 1, tallest = max kept.tallest height})

foreign import ccall unsafe hekhal_letters_open :: CString -> IO (Ptr Face)

foreign import ccall unsafe hekhal_letter :: Ptr Face -> CUInt -> CDouble -> CDouble -> Ptr CInt -> IO (Ptr Word8)

foreign import ccall unsafe hekhal_letter_free :: Ptr Word8 -> IO ()
