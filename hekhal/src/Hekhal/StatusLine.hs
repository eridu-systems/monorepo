-- | The line at the top of an app. It has on the right the place the app is at, the meters, the mode, what is typed of a command and where the window is scrolled to; the columns at its left that are left over are the minibuffer's.
module Hekhal.StatusLine (
    Parts (..),
    statusRow,
    freeWidth,
    scrollPosition,
) where

import Data.Text (Text)
import Data.Text qualified as Text

import Hekhal.Cell (textWidth)
import Hekhal.Internal.Message qualified as Message
import Hekhal.View

-- | What the status line shows: the place as segments, which are clipped from the left when they don't fit, and the meters a page may have for it.
data Parts = Parts
    { path :: [Text]
    , meters :: Text
    , mode :: Text
    , showcmd :: Text
    , scroll :: Text
    }

minibufferWidth :: Int
minibufferWidth = 20

-- | The status line fitted to the width.
statusRow :: Int -> Parts -> [Span]
statusRow width parts = [Span plainStyle (Text.replicate (freeWidth width parts + 1) " "), Span plainStyle{dim = True} pathText, Span plainStyle (separator <> others)]
  where
    (pathText, separator, others) = layoutRight width parts

-- | The columns at the left that the right side of the line leaves free, which the minibuffer takes, and more if it needs them.
freeWidth :: Int -> Parts -> Int
freeWidth width parts = max 0 (width - textWidth pathText - textWidth separator - textWidth others - 1)
  where
    (pathText, separator, others) = layoutRight width parts

layoutRight :: Int -> Parts -> (Text, Text, Text)
layoutRight width parts = (pathText, separator, others)
  where
    rightBudget = max 0 (width - minibufferWidth - 1)
    others = Text.unwords (filter (not . Text.null) [parts.meters, parts.mode, Text.justifyLeft 8 ' ' parts.showcmd, parts.scroll])
    pathBudget = max 0 (rightBudget - textWidth others - 2)
    pathText = clipPath pathBudget parts.path
    separator = if Text.null pathText then "" else "  "

clipPath :: Int -> [Text] -> Text
clipPath budget segments = case dropWhile ((> budget) . textWidth . render) (candidates segments) of
    shown : _ -> render shown
    [] -> case reverse segments of
        name : _ | budget >= 1 -> fitting (budget - 1) name <> "…"
        _ -> ""
  where
    fitting room name = Text.pack (map fst (takeWhile ((<= room) . snd) (zip (Text.unpack name) (scanl1 (+) (map (textWidth . Text.singleton) (Text.unpack name))))))
    candidates [] = []
    candidates whole@(_ : rest) = (False, whole) : [(True, rest') | rest' <- suffixes rest]
    suffixes [] = []
    suffixes ss@(_ : more) = ss : suffixes more
    render (clipped, ss) = (if clipped then "…/" else "") <> Text.intercalate "/" ss

-- | Where the window is scrolled to, as vim's %P gives it, from how far it is scrolled, how tall it shows and its content's height.
scrollPosition :: (Int, Int, Int) -> Text
scrollPosition (top, size, content)
    | top <= 0 = if content <= size then Message.scrolledToAll else Message.scrolledToTop
    | top + size >= content = Message.scrolledToBottom
    | otherwise = Text.justifyRight 3 ' ' (Text.pack (show (top * 100 `div` (content - size))) <> "%")
