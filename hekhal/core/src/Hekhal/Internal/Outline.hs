-- | Closed outlines, as points one after another, and the parts of what is in them.
module Hekhal.Internal.Outline (
    Point,
    evenly,
    arc,
    curve,
    filling,
) where

import Data.List (nub, sort, sortOn)
import Hekhal.Internal.Liquid (Part (..), around)
import Hekhal.Scene (Rectangle (..))

-- | How far across and down.
type Point = (Double, Double)

-- | So many points of an outline, from its first on, each as far from the next one along it.
evenly :: Int -> [Point] -> [Point]
evenly count points = go 0 (zip3 points (drop 1 points <> take 1 points) (drop 1 passed)) [whole * fromIntegral index / fromIntegral count | index <- [0 .. count - 1]]
  where
    passed = scanl (+) 0 (zipWith far points (drop 1 points <> take 1 points))
    whole = last passed
    far (x, y) (x', y') = sqrt ((x' - x) ^ (2 :: Int) + (y' - y) ^ (2 :: Int))
    go from legs = \case
        at : rest | ((x, y), (x', y'), to) : later <- legs -> if at > to && not (null later) then go to later (at : rest) else let part = (at - from) / max 1e-9 (to - from) in (x + (x' - x) * part, y + (y' - y) * part) : go from legs rest
        _ -> []

-- | Around a middle, from an angle to another, in quarter turns, the first of which is from the right down.
arc :: Point -> Double -> Double -> Double -> [Point]
arc (x, y) radius from to = [(x + radius * cos angle, y + radius * sin angle) | step <- [0 .. 8 :: Int], let angle = pi / 2 * (from + (to - from) * fromIntegral step / 8)]

-- | From a point to another, drawn to a third on the way.
curve :: Point -> Point -> Point -> [Point]
curve (x, y) (x', y') (x'', y'') = [(mixed x x' x'', mixed y y' y'') | step <- [0 .. 8 :: Int], let part = fromIntegral step / 8; mixed one two three = (1 - part) ^ (2 :: Int) * one + 2 * part * (1 - part) * two + part * part * three]

-- | What is in an outline, blurred by so much, as upright strips from each of its points to the next one across.
filling :: Double -> [Point] -> [Part]
filling blur points = [Part blur (top' - top, bottom' - bottom) (Rectangle left top (right - left) (max 0.01 (bottom - top))) whole | (left, right) <- zip across (drop 1 across), right - left > 0.001, (top, top', bottom, bottom') <- paired (sortOn (\(up, down) -> up + down) [(levelAt left edge, levelAt right edge) | edge <- edges, spans left right edge])]
  where
    across = nub (sort (map fst points))
    edges = [(min one other, max one other) | (one, other) <- zip points (drop 1 points <> take 1 points), fst one /= fst other]
    spans left right ((from, _), (to, _)) = from <= left && to >= right
    levelAt at ((from, level), (to, level')) = level + (level' - level) * (at - from) / (to - from)
    paired = \case
        (top, top') : (bottom, bottom') : rest -> (top, top', bottom, bottom') : paired rest
        _ -> []
    whole = around [Rectangle x y 0 0 | (x, y) <- points]
