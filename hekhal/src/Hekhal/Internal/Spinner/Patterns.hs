-- | The spinner's patterns: braille dots, four cells wide, each a loop of frames.
module Hekhal.Internal.Spinner.Patterns (patterns) where

import Data.Bits (setBit)
import Data.Char (chr)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ratio (denominator)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

type Dots = [(Int, Int)]

width, height :: Int
width = 8
height = 4

-- | Each pattern's frames, which loop.
patterns :: [[Text]]
patterns = map (map render) [gliders, lissajous, ripple, knightsTour]

gliders :: [Dots]
gliders = slow 2 (map Set.toList (start : takeWhile (/= start) (drop 1 (iterate (life (width, rows)) start))))
  where
    rows = 6
    start = Set.fromList [((x + dx) `mod` width, (y + dy) `mod` rows) | (dx, dy) <- [(0, 0), (4, 3)], (x, y) <- glider]
    glider = [(1, 0), (2, 1), (0, 2), (1, 2), (2, 2)]

life :: (Int, Int) -> Set (Int, Int) -> Set (Int, Int)
life (w, h) cells = Map.keysSet (Map.filterWithKey lives neighbours)
  where
    neighbours = Map.fromListWith (+) [(((x + dx) `mod` w, (y + dy) `mod` h), 1 :: Int) | (x, y) <- Set.toList cells, dx <- [-1, 0, 1], dy <- [-1, 0, 1], (dx, dy) /= (0, 0)]
    lives c n = n == 3 || n == 2 && Set.member c cells

lissajous :: [Dots]
lissajous = [[point (t - k) | k <- [0 .. 5]] | t <- [0 .. period - 1]]
  where
    fx = 1 / 20 :: Rational
    fy = fx * 2 / 3 * (1 + 1 / 40)
    period = lcm (denominator fx) (denominator fy)
    point t = (across width fx t, across height fy t)
    across n f t = round ((1 + sin (2 * pi * fromRational (f * fromIntegral t))) * fromIntegral (n - 1) / 2 :: Double)

ripple :: [Dots]
ripple = [[(x, y) | x <- [0 .. width - 1], y <- [0 .. height - 1], any (ring x y t) drops] | t <- [0 .. period - 1]]
  where
    count = 24 :: Int
    gaps = [10 + floor (12 * fraction (fromIntegral i / golden)) | i <- [1 .. count]] :: [Int]
    places = [(across width (i / plastic), across height (i / plastic ^ (2 :: Int))) | i <- map fromIntegral [0 .. count - 1]]
    drops = zip (scanl (+) 0 gaps) places
    period = sum gaps
    ring x y t (landed, (dx, dy)) = abs (sqrt ((fromIntegral x - dx) ^ (2 :: Int) + (fromIntegral y - dy) ^ (2 :: Int)) - 0.25 * fromIntegral ((t - landed) `mod` period)) < 0.5
    across n a = fraction (0.5 + a) * fromIntegral (n - 1)
    fraction a = a - fromIntegral (floor a :: Int) :: Double
    golden = (1 + sqrt 5) / 2
    plastic = 1.324717957244746

knightsTour :: [Dots]
knightsTour = slow 3 [[p | (i, p) <- zip [0 ..] tour, i <= t, i > t - squares] | t <- [0 .. 2 * squares - 2]]
  where
    squares = width * height
    tour = concat (take 1 (tours [(1, 0)]))
    tours visited@(here : _)
        | length visited == squares = [reverse visited]
        | otherwise = concat [tours (next : visited) | next <- sortOn (length . onward visited) (onward visited here)]
    tours [] = []
    onward visited (x, y) =
        [ p
        | (dx, dy) <- [(1, 2), (2, 1), (2, -1), (1, -2), (-1, -2), (-2, -1), (-2, 1), (-1, 2)]
        , let p@(px, py) = (x + dx, y + dy)
        , px >= 0
        , px < width
        , py >= 0
        , py < height
        , p `notElem` visited
        ]

slow :: Int -> [a] -> [a]
slow k = concatMap (replicate k)

render :: Dots -> Text
render dots = Text.pack [cell c | c <- [0 .. width `div` 2 - 1]]
  where
    cell c = chr (0x2800 + foldl setBit 0 [bit (x - 2 * c) y | (x, y) <- dots, x `div` 2 == c, y >= 0, y < height])
    bit 0 y = if y < 3 then y else 6
    bit _ y = if y < 3 then y + 3 else 7
