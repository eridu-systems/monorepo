-- | What an app shows, with no mention of a backend: layers of styled rows, and the rectangle each widget has been drawn in, for backends that point.
module Hekhal.View (
    Rectangle (..),
    Color (..),
    Style (..),
    plainStyle,
    Span (..),
    Layer (..),
    Picture (..),
    Pixels (..),
    Placement (..),
    View (..),
    CursorShape (..),
    CursorLook (..),
    thinCursor,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word8)
import GHC.Generics (Generic)

-- | A place on the screen, by its left and top and its size.
data Rectangle = Rectangle {left :: Int, top :: Int, width :: Int, height :: Int}
    deriving (Eq, Show)

-- | A colour a program on a terminal asked for: one of the 256 of the palette, which the user's terminal has its own idea of, or a mix of red, green and blue.
data Color = Indexed !Word8 | RGB !Word8 !Word8 !Word8
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | The styles of hekhal's own text: the selection is the only thing in reverse, when the cursor is in it, and shaded when it is not. The colours, `underline`, `struck` and `inverse` (the program's own reverse video, which swaps its colours) are only for what a program on a terminal wrote.
data Style = Style {bold :: !Bool, dim :: !Bool, italic :: !Bool, code :: !Bool, shaded :: !Bool, reversed :: !Bool, foreground :: !(Maybe Color), background :: !(Maybe Color), underline :: !Bool, struck :: !Bool, inverse :: !Bool}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | The style with nothing set.
plainStyle :: Style
plainStyle = Style False False False False False False Nothing Nothing False False False

-- | Text in one style.
data Span = Span {style :: !Style, text :: !Text}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Rows placed in a rectangle of the screen, over what is below, each as wide as the rectangle.
data Layer = Layer {rectangle :: Rectangle, content :: [[Span]]}
    deriving (Eq, Show)

-- | An image, with its size in pixels.
data Picture = Picture {pixelWidth :: Int, pixelHeight :: Int, content :: Pixels}
    deriving (Eq, Show)

-- | The pixels of a picture: three bytes each, red, green and blue, row after row, or a PNG file, which the terminal decodes.
data Pixels = RawPixels ByteString | PngFile ByteString
    deriving (Eq, Show)

-- | A picture over a rectangle of cells, which may reach past `visibleIn`, the part of the screen it may show in, and is not shown where the rectangles `above` it, floats and the like, cover it: on terminals that show images.
data Placement = Placement {name :: Text, rectangle :: Rectangle, visibleIn :: Rectangle, above :: [Rectangle], picture :: Picture}
    deriving (Eq, Show)

-- | The layers, lowest first, where each widget was drawn, by its path as the app names widgets, and where the terminal's own cursor is, if it shows: a thin bar, as insert mode has.
-- | The layers, lowest first, where each widget was drawn, by its path as the app names widgets, where the terminal's own cursor is, if it shows, and how it looks.
data View path = View {layers :: [Layer], areas :: [(path, Rectangle)], cursor :: Maybe (Int, Int), cursorLook :: CursorLook, images :: [Placement]}
    deriving (Eq, Show)

-- | How the cursor is drawn: block, underline or bar (DECSCUSR's three).
data CursorShape = Block | Underline | Bar
    deriving (Eq, Show, Enum, Bounded)

-- | The cursor's shape, and whether it blinks.
data CursorLook = CursorLook {shape :: CursorShape, blinking :: Bool}
    deriving (Eq, Show)

-- | The cursor of hekhal's own text: a steady bar, as insert mode has.
thinCursor :: CursorLook
thinCursor = CursorLook Bar False
