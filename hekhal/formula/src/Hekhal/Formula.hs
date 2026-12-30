-- | LaTeX's formulas, laid out by RaTeX for KaTeX's fonts.
module Hekhal.Formula (
    formula,
    Mode (..),
    Formula (..),
    Mark (..),
    Shape (..),
    Step (..),
    Color (..),
) where

import Control.Exception (bracket)
import Control.Monad (guard)
import Data.Aeson (Value, decodeStrict, withObject, (.:))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Word (Word8)
import Foreign (nullPtr)
import Foreign.C (CInt (..), CString)
import System.IO.Unsafe (unsafePerformIO)

-- | Among text, or on a line of its own.
data Mode = Inline | Display
    deriving (Bounded, Enum, Eq, Show)

-- | Its height is above the baseline, and its depth below.
data Formula = Formula {width, height, depth :: Double, marks :: [Mark]}
    deriving (Eq, Show)

-- | A shape at a place from the left end of the baseline, down positive. Without a colour it has the text's.
data Mark = Mark {left, top :: Double, color :: Maybe Color, shape :: Shape}
    deriving (Eq, Show)

data Shape
    = -- | A character with its pen at the place, in a file of KaTeX's fonts, or in none of them.
      Glyph {file :: Maybe FilePath, size :: Double, character :: Char}
    | -- | A filled rectangle with its left top corner at the place.
      Rule {width, height :: Double}
    | -- | Each part, from one `Move` to the next, is filled by itself.
      Fill [Step]
    | -- | A line of a width.
      Stroke Double [Step]
    deriving (Eq, Show)

-- | A step of a path, by its points from the place of the mark.
data Step = Move Point | Line Point | Quadratic Point Point | Cubic Point Point Point | Close
    deriving (Eq, Show)

type Point = (Double, Double)

data Color = Color {red, green, blue :: Word8}
    deriving (Eq, Show)

-- | The formula at the size of an em, unless its source can't be read.
formula :: Mode -> Double -> Text -> Maybe Formula
formula mode size source = do
    guard (not (Text.elem '\0' source))
    list <- unsafePerformIO (displayList mode source)
    decodeStrict list >>= parseMaybe (formulaOf size)

displayList :: Mode -> Text -> IO (Maybe ByteString.ByteString)
displayList mode source = ByteString.useAsCString (Text.encodeUtf8 source) \latex ->
    bracket (hekhal_formula latex (fromIntegral (fromEnum mode))) ratex_free_display_list \list ->
        if list == nullPtr then pure Nothing else Just <$> ByteString.packCString list

formulaOf :: Double -> Value -> Parser Formula
formulaOf size = withObject "DisplayList" \list -> do
    let sized key = (size *) <$> list .: key
    height <- sized "height"
    Formula <$> sized "width" <*> pure height <*> sized "depth" <*> (list .: "items" >>= fmap (concat @[]) . traverse (marksOf size height))

-- | An item's place is from the left top corner, but a line's is the middle of its left end.
marksOf :: Double -> Double -> Value -> Parser [Mark]
marksOf size baseline = withObject "DisplayItem" \item -> do
    let sized key = (size *) <$> item .: key
    left <- sized "x"
    top <- subtract baseline <$> sized "y"
    color <- item .: "color" >>= colorOf
    let mark shape = [Mark{left, top, color, shape}]
    item .: "type" >>= \case
        "GlyphPath" -> do
            font <- item .: "font"
            mark <$> (Glyph (fileOf font) <$> sized "scale" <*> (toEnum <$> item .: "char_code"))
        "Rect" -> mark <$> (Rule <$> sized "width" <*> sized "height")
        "Line" -> do
            width <- sized "width"
            height <- sized "thickness"
            isDashed <- item .: "dashed"
            let dash = 4 * height
                line start length' = Mark{left = left + start, top = top - height / 2, color, shape = Rule length' height}
            pure if isDashed then [line start (min dash (width - start)) | start <- takeWhile (< width) (iterate (+ 2 * dash) 0)] else [line 0 width]
        "Path" -> do
            isFilled <- item .: "fill"
            -- RaTeX leaves the width of a line to who draws it; this is KaTeX's of \cancel
            mark . (if isFilled then Fill else Stroke (0.046 * size)) <$> (item .: "commands" >>= traverse @[] (stepOf size))
        other -> fail (Text.unpack other)

-- | The names of RaTeX's fallbacks are of fonts that it doesn't have.
fileOf :: Text -> Maybe FilePath
fileOf font
    | font `elem` ["CJK-Regular", "CJK-Fallback", "Emoji-Fallback"] = Nothing
    | otherwise = Just ("KaTeX_" <> Text.unpack font <> ".ttf")

stepOf :: Double -> Value -> Parser Step
stepOf size = withObject "PathCommand" \step -> do
    let point x y = (,) <$> ((size *) <$> step .: x) <*> ((size *) <$> step .: y)
    step .: "type" >>= \case
        "MoveTo" -> Move <$> point "x" "y"
        "LineTo" -> Line <$> point "x" "y"
        "QuadTo" -> Quadratic <$> point "x1" "y1" <*> point "x" "y"
        "CubicTo" -> Cubic <$> point "x1" "y1" <*> point "x2" "y2" <*> point "x" "y"
        "Close" -> pure Close
        other -> fail (Text.unpack other)

-- | The alpha that hekhal_formula.c gives the text's own colour tells it from the others.
colorOf :: Value -> Parser (Maybe Color)
colorOf = withObject "Color" \color -> do
    alpha <- color .: "a"
    let channel key = round . (* 255) <$> (color .: key :: Parser Double)
    if alpha == (0.5 :: Double) then pure Nothing else Just <$> (Color <$> channel "r" <*> channel "g" <*> channel "b")

foreign import ccall hekhal_formula :: CString -> CInt -> IO CString

foreign import ccall unsafe ratex_free_display_list :: CString -> IO ()
