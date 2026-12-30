{-# LANGUAGE StrictData #-}

-- | What glass and mercury have in common: numbers on springs, and shapes that surface tension rounds.
module Hekhal.Internal.Liquid (
    Edge (..),
    Spring (..),
    restingAt,
    swung,
    settled,
    fluid,
    quickness,
    travelling,
    slowing,
    stretchy,
    feeding,
    Part (..),
    filled,
    unslanted,
    tense,
    slanted,
    metal,
    metalBlur,
    around,
    gaps,
    apart,
    smooth,
    ball,
    Side (..),
    swollen,
    towards,
) where

import Hekhal.Scene (Rectangle (..))

data Edge = Edge {at, speed, goal :: Double, spring :: Spring}

-- | How many radians a second it swings, and what part it is damped by of what would keep it from swinging.
data Spring = Spring {rate, damping :: Double}

restingAt :: Double -> Edge
restingAt place = Edge place 0 place (Spring 1 1)

-- | So many seconds later: the damped spring's motion as it is after any time, so that it is the same however often it is drawn.
swung :: Double -> Edge -> Edge
swung seconds (Edge at speed goal spring@Spring{rate, damping}) = Edge (goal + there) speed' goal spring
  where
    from = at - goal
    (there, speed')
        | damping >= 1 = let push = speed + rate * from in (exp (-rate * seconds) * (from + push * seconds), exp (-rate * seconds) * (speed - rate * push * seconds))
        | otherwise = (fade * (from * cos turn + side * sin turn), fade * ((swing * side - pull * from) * cos turn - (swing * from + pull * side) * sin turn))
    (pull, swing) = (damping * rate, rate * sqrt (1 - damping * damping))
    (fade, turn) = (exp (-pull * seconds), swing * seconds)
    side = (speed + pull * from) / swing
{-# INLINE swung #-}

-- | How all that is liquid goes somewhere: glass, mercury, ink, and what is written on them.
fluid :: Spring
fluid = Spring 50 0.73

-- | How many times as fast something goes that has so many units to go: the springs are for 100, and twice as far takes about half as long again. What is less than its own size counts less, or it would be there in no time.
quickness :: Double -> Double
quickness way = (usual / (way + near)) ** grows
  where
    (usual, near, grows) = slowing

-- | What a way is compared with, what is added to it, and by which power of the way the time grows.
slowing :: (Double, Double, Double)
slowing = (130, 30, logBase 2 1.5)

-- | A spring for so long a way.
travelling :: Double -> Spring -> Spring
travelling way spring = spring{rate = quickness way * spring.rate}

-- | How much faster than its middle the front of what is liquid is, and how much slower its back, as a part.
stretchy :: Double
stretchy = 0.5

-- | What makes room for more, on a page or in a window. It is as heavy as the glass over what is chosen.
feeding :: Spring
feeding = Spring 70 0.73

-- | Whether an edge is where it goes, to a tenth of a unit.
settled :: Edge -> Bool
settled edge = abs (edge.at - edge.goal) < 0.1 && abs edge.speed < 5

-- | Rectangles, each blurred by so much, are a shape: what is inside it is where they add up to more than a half. Each is a part of a body, whose upper half mirrors what is above it. Its top and bottom may slant: at its right they are so much further down than at its left.
data Part = Part {blur :: Double, slant :: (Double, Double), place, body :: Rectangle}
    deriving (Eq, Show)

-- | How much of a shape is at a place, near enough: a logistic curve is for the normal distribution's.
filled :: Double -> Double -> [Part] -> Double
filled x y parts = sum [along x place.left place.width blur * along y (place.top + right * top) (place.height + right * (bottom - top)) blur | Part blur (top, bottom) place _ <- parts, let right = max 0 (min 1 ((x - place.left) / max 0.0001 place.width))]
  where
    along at from size blur = below ((at - from) / blur) - below ((at - from - size) / blur)
    below z = 1 / (1 + exp (-1.7 * z))

-- | The shape of rectangles, and by what more it is rounded than at rest. The smaller it is, the rounder, but what is lower than a line is a box with corners.
tense :: Double -> [Rectangle] -> [Part]
tense rounder places = slanted rounder [(place, unslanted) | place <- places]

-- | The same, of what slants.
slanted :: Double -> [(Rectangle, (Double, Double))] -> [Part]
slanted _ [] = []
slanted rounder places = map (\(place, slant) -> Part (max 0.3 (rounder * min (4.5 + 1.5 * exp ((18 - whole.height) / 20)) (min whole.width whole.height / (if whole.height < 15 then 5.5 else 3.2)))) slant place whole) places
  where
    whole = around [Rectangle place.left (place.top + min 0 top) place.width (max place.height (place.height + bottom) - min 0 top) | (place, (top, bottom)) <- places]

-- | No slant.
unslanted :: (Double, Double)
unslanted = (0, 0)

-- | Metal has a narrow rim, so that what is near keeps its shape and its light.
metalBlur :: Double
metalBlur = 2.6

-- | A rectangle of metal, with corners of a radius.
metal :: Double -> Rectangle -> [Part]
metal radius whole@(Rectangle left top width height)
    | round' < 1 = [Part metalBlur unslanted whole whole]
    | otherwise = concat [[strip (top + at) by, strip (top + height - at - high) by] | index <- [0 .. steps - 1], let { at = high * index }, let { down = round' - at - high / 2 }, let { by = round' - sqrt (round' * round' - down * down) }] <> [Part metalBlur unslanted (Rectangle left (top + round') width (height - 2 * round')) whole]
  where
    round' = min radius (min width height / 2)
    steps = fromIntegral (ceiling (round' / 2) :: Int)
    high = round' / steps
    strip from by = Part metalBlur unslanted (Rectangle (left + by) from (width - 2 * by) high) whole

-- | The rectangle that some are in.
around :: [Rectangle] -> Rectangle
around places = Rectangle left top (maximum [place.left + place.width | place <- places] - left) (maximum [place.top + place.height | place <- places] - top)
  where
    (left, top) = (minimum (map (.left) places), minimum (map (.top) places))

-- | How far apart two rectangles are, across and down. Below nothing, they overlap.
gaps :: Rectangle -> Rectangle -> (Double, Double)
gaps one other = (between one.left one.width other.left other.width, between one.top one.height other.top other.height)
  where
    between from size from' size' = max (from' - from - size) (from - from' - size')

-- | How far apart two rectangles are, or nothing if they touch.
apart :: Rectangle -> Rectangle -> Double
apart one other = let (across, down) = gaps one other in sqrt (max 0 across ^ (2 :: Int) + max 0 down ^ (2 :: Int))

-- | A round drop of a radius around a place, as a square blurred by so much of its size is round.
ball :: Double -> Double -> Double -> Part
ball radius x y = Part (radius / 1.46) unslanted (Rectangle (x - 1.096 * radius) (y - 1.096 * radius) (2.192 * radius) (2.192 * radius)) (Rectangle (x - radius) (y - radius) (2 * radius) (2 * radius))

data Side = LeftSide | RightSide | Head | Foot
    deriving (Eq, Show)

-- | What a rectangle swells by on a side: around a place along it, so long, and at most so thick.
swollen :: Rectangle -> Side -> Double -> Double -> Double -> [Rectangle]
swollen (Rectangle left top width height) side at long thick = [strip index (long * share) | thick > 0.02, (index, share) <- [(0, 1), (1, 0.55)]]
  where
    half = thick / 2
    strip index size = case side of
        LeftSide -> Rectangle (left - half * (index + 1)) (within top height size) half size
        RightSide -> Rectangle (left + width + half * index) (within top height size) half size
        Head -> Rectangle (within left width size) (top - half * (index + 1)) size half
        Foot -> Rectangle (within left width size) (top + height + half * index) size half
    within from size part = max from (min (from + size - part) (at - part / 2))

-- | What the first of two rectangles swells by towards the other, if they don't touch: by at most so much, and the less the further apart they are.
towards :: Double -> Rectangle -> Rectangle -> [Rectangle]
towards most one other
    | far <= 0 = []
    | down > across = swollen one (if other.top > one.top then Foot else Head) (other.left + other.width / 2) (0.8 * min one.width (max 36 other.width)) thick
    | otherwise = swollen one (if other.left > one.left then RightSide else LeftSide) (other.top + other.height / 2) (0.8 * min one.height (max 36 other.height)) thick
  where
    (across, down) = gaps one other
    far = apart one other
    thick = most * (1 - smooth 2 44 far)

-- | From 0 at the first number to 1 at the second, with no corner.
smooth :: Double -> Double -> Double -> Double
smooth from to at = let part = max 0 (min 1 ((at - from) / (to - from))) in part * part * (3 - 2 * part)
