-- | Text as glyphs of fonts, by HarfBuzz: which glyphs, and how wide.
module Hekhal.Internal.Shape (
    Fonts (faces),
    loadFonts,
    Font (..),
    Glyph (..),
    shape,
    offsets,
    bearings,
    Metrics (..),
    metrics,
) where

import Control.Exception (throwIO)
import Data.Array (Array, bounds, listArray, (!))
import Data.Function (on)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (groupBy, scanl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Foreign qualified as Text
import Data.Text.Unsafe qualified as Text (Iter (..), iter)
import Data.Word (Word32)
import Foreign (FunPtr, Int32, Ptr, alloca, nullPtr, peek, peekByteOff)
import Foreign.C (CInt (..), CString, CUInt (..), withCString)
import Foreign.ForeignPtr (ForeignPtr, newForeignPtr, withForeignPtr)
import Hekhal.Scene (Style (..))
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

-- | A font's file, and what HarfBuzz knows of it at a size of 'unitsPerEm'.
data Font = Font {file :: FilePath, handle :: ForeignPtr HBFont}

-- | The fonts by number, and what was shaped with them lately. Those from 'styled' on are the fallbacks, in order, for characters that a style's own font lacks.
data Fonts = Fonts {faces :: Array Int Font, lately :: IORef Lately}

-- | Texts by the numbers of their styles' fonts and their sizes. Once the new ones are many, those that weren't asked for since the last time go.
data Lately = Lately {new, before :: Map (Int, Double, Text) Shaped}

-- | A text's glyphs in the order they are drawn, and how far each of its characters begins from its left edge, and the end after the last.
data Shaped = Shaped {glyphs :: [Glyph], starts :: [Double]}

data HBFont

data HBBuffer

-- | A glyph of the font of a number, drawn an offset from the pen, up if positive, which then moves on by the advance. Of the text it is for it knows the first character.
data Glyph = Glyph {font :: Int, index :: Word32, character :: Int, advance :: Double, right :: Double, up :: Double}
    deriving (Eq, Show)

unitsPerEm :: Double
unitsPerEm = 65536

-- | The names, without @.ttf@, of the styles' fonts, by number.
styled :: [String]
styled = [face <> "-" <> style | face <- ["Prose", "Code"], style <- ["Thin", "Regular", "Bold", "ThinItalic", "Italic", "BoldItalic"]]

-- | The fonts in a directory: @Prose-Regular.ttf@ and the rest of 'styled', and every other @.ttf@ as a fallback, in the order of their names.
loadFonts :: FilePath -> IO Fonts
loadFonts directory = do
    names <- listDirectory directory
    let own = map (<> ".ttf") styled
        fallbacks = Map.keys (Map.fromList [(name, ()) | name <- names, ".ttf" `Text.isSuffixOf` Text.pack name, name `notElem` own])
    fonts <- traverse (load . (directory </>)) (own <> fallbacks)
    Fonts (listArray (0, length fonts - 1) fonts) <$> newIORef (Lately Map.empty Map.empty)
  where
    load file = do
        handle <- withCString file hekhal_font_open
        if handle == nullPtr
            then throwIO (userError (file <> " isn't a font that can be read"))
            else Font file <$> newForeignPtr hekhal_font_close handle

fontOf :: Style -> Int
fontOf style = 6 * fromEnum style.face + fromEnum style.weight + (if style.italic then 3 else 0)

-- | The glyphs of a text at a size, in the order they are drawn.
shape :: Fonts -> Double -> Style -> Text -> [Glyph]
shape fonts size style text = (shaped fonts size style text).glyphs

-- | How far each character of a text begins from its left edge, and the end after the last.
offsets :: Fonts -> Double -> Style -> Text -> [Double]
offsets fonts size style text = (shaped fonts size style text).starts

shaped :: Fonts -> Double -> Style -> Text -> Shaped
shaped fonts size style text = unsafePerformIO $ atomicModifyIORef' fonts.lately \known -> case Map.lookup key known.new of
    Just it -> (known, it)
    Nothing ->
        let glyphs = shapedAnew fonts size style text
            it = Map.findWithDefault Shaped{glyphs, starts = startsOf text glyphs} key known.before
         in (if Map.size known.new < 4096 then known{new = Map.insert key it known.new} else Lately (Map.singleton key it) known.new, it)
  where
    key = (fontOf style, size, text)

-- | A soft hyphen is where a word has been broken, so it shows.
shapedAnew :: Fonts -> Double -> Style -> Text -> [Glyph]
shapedAnew fonts size style text = [glyph{advance = glyph.advance * scale, right = glyph.right * scale, up = glyph.up * scale} | glyph <- go (fontOf style : [length styled .. snd (bounds fonts.faces)]) 0 (Text.map (\character -> if character == '\xAD' then '-' else character) text)]
  where
    scale = size / unitsPerEm
    go candidates start stretch = case candidates of
        [] -> []
        [final] -> with final
        chosen : others -> let glyphs = with chosen in concatMap (retried others glyphs) (groupBy ((==) `on` missing) glyphs)
      where
        with font = [glyph{character = glyph.character + start} | glyph <- shapeWith fonts font stretch]
        missing glyph = glyph.index == 0
        -- what is missing ends where the next glyph that isn't begins
        retried others all' glyphs
            | any missing glyphs =
                let from = minimum (map (.character) glyphs)
                    to = minimum (start + Text.length stretch : [glyph.character | glyph <- all', not (missing glyph), glyph.character > from])
                 in go others from (Text.take (to - from) (Text.drop (from - start) stretch))
            | otherwise = glyphs

shapeWith :: Fonts -> Int -> Text -> [Glyph]
shapeWith fonts number text = unsafePerformIO $ withForeignPtr (fonts.faces ! number).handle \font -> Text.withCStringLen text \(bytes, size) -> do
    buffer <- hekhal_shape font bytes (fromIntegral size)
    glyphs <- alloca \count -> do
        infos <- hb_buffer_get_glyph_infos buffer count
        positions <- hb_buffer_get_glyph_positions buffer count
        shown <- fromIntegral <$> peek count
        traverse (glyphAt infos positions) (takeWhile (< shown) [0 ..])
    hb_buffer_destroy buffer
    pure glyphs
  where
    -- hb_glyph_info_t and hb_glyph_position_t are each five fields of four bytes
    glyphAt infos positions at = do
        index <- peekByteOff infos (20 * at)
        cluster <- peekByteOff infos (20 * at + 8) :: IO Word32
        let position field = fromIntegral <$> (peekByteOff positions (20 * at + 4 * field) :: IO Int32)
        advance <- position 0
        right <- position 2
        up <- position 3
        pure Glyph{font = number, index, character = Map.findWithDefault 0 (fromIntegral cluster) characters, advance, right, up}
    characters = Map.fromDistinctAscList (zip (scanl' (+) 0 [step | Text.Iter _ step <- iterations 0]) [0 ..]) :: Map Int Int
    iterations at
        | at >= Text.lengthWord8 text = []
        | otherwise = let next@(Text.Iter _ step) = Text.iter text at in next : iterations (at + step)

-- | Characters that share a glyph have equal parts of it.
startsOf :: Text -> [Glyph] -> [Double]
startsOf text glyphs = go 0 0 (Map.toAscList widths)
  where
    widths = Map.fromListWith (+) [(glyph.character, glyph.advance) | glyph <- glyphs]
    go at place = \case
        [] -> replicate (Text.length text - at + 1) place
        (from, width) : rest ->
            let to = case rest of
                    (next, _) : _ -> next
                    [] -> Text.length text
                part = width / fromIntegral (to - from)
             in replicate (from - at) place <> [place + part * fromIntegral step | step <- takeWhile (< to - from) [0 ..]] <> go to (place + width) rest

-- | How much of a glyph's advance at a size is before its ink and after it: nothing if it has no ink.
bearings :: Fonts -> Double -> Glyph -> (Double, Double)
bearings fonts size glyph = unsafePerformIO $ withForeignPtr (fonts.faces ! glyph.font).handle \font -> alloca \before -> alloca \after -> do
    hekhal_glyph_bearings font (fromIntegral glyph.index) before after
    let sized units = fromIntegral units * size / unitsPerEm
    (,) . sized <$> peek before <*> (sized <$> peek after)

-- | How far a style's font reaches above and below the baseline, and how high its x is.
data Metrics = Metrics {ascent :: Double, descent :: Double, xHeight :: Double}
    deriving (Eq, Show)

metrics :: Fonts -> Double -> Style -> Metrics
metrics fonts size style = unsafePerformIO $ withForeignPtr (fonts.faces ! fontOf style).handle \font -> do
    ascent <- hekhal_font_ascent font
    descent <- hekhal_font_descent font
    xHeight <- hekhal_font_height font (fromIntegral (fromEnum 'x'))
    let sized units = fromIntegral units * size / unitsPerEm
    pure Metrics{ascent = sized ascent, descent = sized descent, xHeight = sized xHeight}

foreign import ccall unsafe hekhal_font_open :: CString -> IO (Ptr HBFont)

foreign import ccall unsafe "&hekhal_font_close" hekhal_font_close :: FunPtr (Ptr HBFont -> IO ())

foreign import ccall unsafe hekhal_font_ascent :: Ptr HBFont -> IO CInt

foreign import ccall unsafe hekhal_font_descent :: Ptr HBFont -> IO CInt

foreign import ccall unsafe hekhal_font_height :: Ptr HBFont -> CUInt -> IO CInt

foreign import ccall unsafe hekhal_glyph_bearings :: Ptr HBFont -> CUInt -> Ptr CInt -> Ptr CInt -> IO ()

foreign import ccall unsafe hekhal_shape :: Ptr HBFont -> CString -> CInt -> IO (Ptr HBBuffer)

foreign import ccall unsafe hb_buffer_get_glyph_infos :: Ptr HBBuffer -> Ptr CUInt -> IO (Ptr ())

foreign import ccall unsafe hb_buffer_get_glyph_positions :: Ptr HBBuffer -> Ptr CUInt -> IO (Ptr ())

foreign import ccall unsafe hb_buffer_destroy :: Ptr HBBuffer -> IO ()
