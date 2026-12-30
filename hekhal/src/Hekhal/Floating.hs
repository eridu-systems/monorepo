-- | A window floating over the screen, in a round border with its title and scrollbar over the border.
module Hekhal.Floating (
    FloatingWindow (..),
    drawFloating,
    toastFloat,
) where

import Data.Text (Text)

import Data.Text qualified as Text

import Hekhal.Cell (textWidth)
import Hekhal.Layout.Wrap (wrap)
import Hekhal.Terminal.Widget (Path, Widget (..), stack)
import Hekhal.Text (Flow (..), TextWidget (..), textWidget)
import Hekhal.View
import Hekhal.Window

-- | A window that floats over the others, with its title and place, the widgets it shows and the cursor in them.
data FloatingWindow = FloatingWindow {title :: Text, rectangle :: Rectangle, tree :: Widget, cursor :: Window}

-- | The floating as a layer, and where its window's widgets are.
drawFloating :: FloatingWindow -> (Layer, [(Path, Rectangle)])
drawFloating floating = (Layer floating.rectangle (top : middle <> [bottom]), areas)
  where
    width = floating.rectangle.width
    height = floating.rectangle.height
    innerWidth = max 0 (width - 2)
    innerHeight = max 0 (height - 2)
    body = inSight floating.tree innerWidth innerHeight floating.cursor
    (rows, innerAreas) = drawWindow floating.tree innerWidth innerHeight body
    areas = [(path, r{left = r.left + floating.rectangle.left + 1, top = r.top + floating.rectangle.top + 1}) | (path, r) <- innerAreas]
    border = Span plainStyle
    top
        | Text.null floating.title = [border ("╭" <> Text.replicate innerWidth "─" <> "╮")]
        | otherwise = [border (Text.take width ("╭ " <> titleFitted <> " " <> Text.replicate (max 0 (width - 4 - textWidth titleFitted)) "─" <> "╮"))]
    titleFitted = Text.take (max 0 (width - 5)) floating.title
    bottom = [border ("╰" <> Text.replicate innerWidth "─" <> "╯")]
    middle = [border "│" : row <> [border (if inThumb i then "█" else "│")] | (i, row) <- zip [0 ..] rows]
    inThumb i = case windowScroll floating.tree innerWidth innerHeight body of
        Just (scrolled, shown, content)
            | content > shown ->
                let start = scrolled * innerHeight `div` content
                    size = max 1 (shown * innerHeight `div` content)
                 in i >= start && i < start + size
        _ -> False

-- | What an app has to say, in a float with no title in the bottom right corner, flush with the screen's edges.
toastFloat :: Int -> Int -> Text -> FloatingWindow
toastFloat width height text =
    FloatingWindow
        { title = ""
        , rectangle = Rectangle (width - boxWidth) (height - boxHeight) boxWidth boxHeight
        , tree = stack True [Leaf (textWidget Wrapped False text){gutter = 0}]
        , cursor = viewing
        }
  where
    rows = Text.splitOn "\n" text
    boxWidth = min (max 20 (width * 2 `div` 3)) (maximum (10 : map ((+ 4) . textWidth) rows))
    wrappedRows = sum [max 1 (length (wrap (boxWidth - 4) row)) | row <- rows]
    boxHeight = min (height - 1) (wrappedRows + 2)
