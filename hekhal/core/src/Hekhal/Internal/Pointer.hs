-- | The mouse's cursor: a drop of glass in the shape of an arrow, which over text is drawn out to a line. Its tip is where the mouse is, and it is drawn out and bent along its way. Over a link it fills its dent, and it runs together with glass that it comes to; then a bead in the glass is where the mouse is. While it chooses text it draws the glass along. It draws what is near it to itself.
module Hekhal.Internal.Pointer (
    Pointer (over),
    Grip (..),
    pointedAt,
    onward,
    linkAt,
    advanced,
    resting,
    shape,
    bead,
    clickable,
    joined,
    boundsOf,
    onPixels,
    drawnTo,
) where

import Data.List (find, minimumBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Ord (comparing)
import Hekhal.Internal.Dent (Link (..), glassIn, linksOf)
import Hekhal.Internal.Liquid
import Hekhal.Internal.Outline (Point, arc, curve, evenly, filling)
import Hekhal.Scene (Frame (..), Item (..), Lead, Pane (..), Rectangle (..), Run (..), Scene (..), inWindow)

-- | Whether the mouse chooses text, as its button is down.
data Grip = Loose | Held
    deriving (Eq, Show)

-- | Where it is in the window and over which pane, two places that come after it, the nearer one first, which tell the way that it came, how far it is from an arrow, at 0, to a line, at 1, how much of it is around a link, and the sides of that, how much of it is in glass, and how much it holds on to that while it chooses.
data Pointer = Pointer {grip :: Grip, x, y :: Double, over :: Maybe Int, after :: (Place, Place), line :: Edge, melted :: Edge, sides :: Sides, sunk, holding :: Edge}

-- | How far across and down.
type Place = (Edge, Edge)

data Sides = Sides {left, top, right, bottom :: Edge}

-- | The mouse has moved to a place, or come into the window there.
pointedAt :: Scene -> Grip -> (Double, Double) -> Maybe Pointer -> Pointer
pointedAt scene grip (x, y) = \case
    Nothing -> Pointer grip x y over (at, at) (restingAt beam) (restingAt melted) (sidesOf restingAt around') (restingAt sunk) (restingAt holding)
    Just it ->
        Pointer
            grip
            x
            y
            over
            (comes 2 (fst it.after), comes 1 (snd it.after))
            (to beam it.line)
            (to melted it.melted)
            ( case link of
                Nothing -> it.sides
                Just _ | it.melted.at < 0.05 -> sidesOf restingAt around'
                Just _ -> Sides (to around'.left it.sides.left) (to around'.top it.sides.top) (to (around'.left + around'.width) it.sides.right) (to (around'.top + around'.height) it.sides.bottom)
            )
            (to sunk it.sunk)
            (to holding it.holding)
  where
    to goal edge = edge{goal, spring = fluid}
    at = (restingAt x, restingAt y)
    comes faster (across, down) = let spring = fluid{rate = faster * fluid.rate} in (across{goal = x, spring}, down{goal = y, spring})
    pane' = paneAt scene x y
    over = fst <$> pane'
    text = textAt scene x y
    link = if grip == Held then Nothing else linkUnder scene x y
    beam = if isJust text then 1 else 0
    melted = if isJust link then 1 else 0
    around' = maybe (Rectangle x y 0 0) fst link
    sidesOf rest place = Sides (rest place.left) (rest place.top) (rest (place.left + place.width)) (rest (place.top + place.height))
    -- glass takes it in before it is wholly there
    sunk = if or [apart (Rectangle x y 0 0) (inWindow pane place) < 4 | Just (_, pane) <- [pane'], Glass places <- Map.elems pane.items, place <- glassIn pane places] then 1 else 0
    holding = if grip == Held then 1 else 0

-- | What is under it has changed.
onward :: Scene -> Pointer -> Pointer
onward scene it = pointedAt scene it.grip (it.x, it.y) (Just it)

holds :: Double -> Double -> Rectangle -> Bool
holds x y place = x >= place.left && x < place.left + place.width && y >= place.top && y < place.top + place.height

-- | The highest pane at a place.
paneAt :: Scene -> Double -> Double -> Maybe (Int, Pane)
paneAt scene x y = find (holds x y . (.frame.place) . snd) (Map.toDescList scene.panes)

-- | The line of text at a place.
textAt :: Scene -> Double -> Double -> Maybe (Rectangle, [Run])
textAt scene x y = do
    (_, pane) <- paneAt scene x y
    find (\(place, _) -> holds x y place{left = place.left - 3, width = place.width + 6}) [(inWindow pane place, [Run (left + pane.frame.place.left) style text lead | Run left style text lead <- runs]) | Line{place, runs} <- Map.elems pane.items]

-- | The dent of a link at a place, and what a click there does.
linkUnder :: Scene -> Double -> Double -> Maybe (Rectangle, Lead)
linkUnder scene x y = do
    (_, pane) <- paneAt scene x y
    listToMaybe [(outline, link.lead) | line <- Map.elems pane.items, link <- linksOf line, let outline = inWindow pane link.outline, holds x y outline || holds x y (inWindow pane link.place)]

-- | What a click at a place does, if that isn't only to put the cursor there.
linkAt :: Scene -> Double -> Double -> Maybe Lead
linkAt scene x y = snd <$> linkUnder scene x y

advanced :: Double -> Pointer -> Pointer
advanced seconds it = it{after = (slid' (fst it.after), slid' (snd it.after)), line = part it.line, melted = part it.melted, sides = Sides (slid it.sides.left) (slid it.sides.top) (slid it.sides.right) (slid it.sides.bottom), sunk = part it.sunk, holding = part it.holding}
  where
    slid' (across, down) = (slid across, slid down)
    slid edge = let there = swung seconds edge in if settled there then restingAt there.goal else there
    part edge = let there = swung seconds edge in if abs (there.at - there.goal) < 0.004 && abs there.speed < 0.05 then restingAt there.goal else there

resting :: Pointer -> Bool
resting it = and [edge.at == edge.goal | edge <- concat [[across, down] | (across, down) <- [fst it.after, snd it.after]] <> [it.line, it.melted, it.sides.left, it.sides.top, it.sides.right, it.sides.bottom, it.sunk, it.holding]]

-- | Where its edges are on pixels, of which so many are in a unit.
onPixels :: Double -> Pointer -> Pointer
onPixels density it = it{x = near it.x, y = near it.y}
  where
    near at = fromIntegral (round (at * density) :: Int) / density

-- | The drop. The tip of the arrow is at the place, and the line is around it.
shape :: Pointer -> [Part]
shape it = swelling melted (around (map (.place) drop')) it <> drop'
  where
    melted = max 0 (min 1 it.melted.at)
    drop' = form melted it

form :: Double -> Pointer -> [Part]
form melted it = filling (0.45 + 3.5 * melted) [(mixed melted (it.x + across) x, mixed melted (it.y + down) y) | ((across, down), (x, y)) <- zip (map (flying . small) (zipWith between (outlined arrow) (outlined beam))) (outlined link)]
  where
    -- from the tip on, clockwise
    outlined = evenly 96
    arrow = (0, 0) : curve (15.4, 15.4) (17.9, 17.9) (14.6, 18.8) <> curve (2.8, 23.7) (0, 24.8) (0, 21.8)
    beam = arc (0, -9.8) 2.6 3 4 <> arc (0, 9.8) 2.6 0 2 <> arc (0, -9.8) 2.6 2 3
    link =
        let Sides{left, top, right, bottom} = it.sides
            round' = max 0.1 (min 5 (min (right.at - left.at) (bottom.at - top.at) / 2))
         in concat [arc (across, down) round' quarter (quarter + 1) | (across, down, quarter) <- [(left.at + round', top.at + round', 2), (right.at - round', top.at + round', 3), (right.at - round', bottom.at - round', 0), (left.at + round', bottom.at - round', 1)]]
    between (x, y) (x', y') = (mixed it.line.at x x', mixed it.line.at y y')
    -- what is in glass is a part of that
    small (across, down) = let part = 1 - max 0 (min 1 it.sunk.at) in (part * across, part * down)
    -- it stretches along its way, and is as much thinner across it, but still has its tip where the mouse is
    flying (across, down) =
        let along = (1 + drawn) * (across * ahead + down * under)
            beside = (down * ahead - across * under) / (1 + drawn)
            turned = bent * along
            (along', beside') = if abs bent < 0.0005 then (along, beside) else (sin turned / bent - beside * sin turned, (1 - cos turned) / bent + beside * cos turned)
         in (along' * ahead - beside' * under, along' * under + beside' * ahead)
    from (across, down) = (it.x - across.at, it.y - down.at)
    long (across, down) = sqrt (across * across + down * down) :: Double
    (near, far) = (from (fst it.after), from (snd it.after))
    drawn = 1.1 * long far / (long far + 60)
    -- how much the circle through where it is and was turns on each unit of its way, and which way it goes there now; where it has turned back there is no such circle
    bent = max (-0.04) (min 0.04 (2 * (fst far * snd near - snd far * fst near) / ((long near + 3) * (long far + 3) * (long apart' + 3)))) * smooth 0.2 0.9 onwards * smooth 4 24 (long far)
    onwards = (fst near * fst apart' + snd near * snd apart') / (long near * long apart' + 1)
    apart' = (fst far - fst near, snd far - snd near)
    (ahead, under)
        | long far < 0.01 = (1, 0)
        | otherwise = let turn = asin (max (-1) (min 1 (bent * long far / 2))); (across, down) = (fst far / long far, snd far / long far) in (across * cos turn - down * sin turn, across * sin turn + down * cos turn)

mixed :: Double -> Double -> Double -> Double
mixed part one other = one + (other - one) * part

-- | How much of it is around what can be clicked, from 0 to 1.
clickable :: Pointer -> Double
clickable it = max 0 (min 1 it.melted.at)

-- | How much of it is in glass, from 0 to 1.
inGlass :: Pointer -> Double
inGlass it = max 0 (min 1 it.sunk.at)

-- | Where the mouse is in glass: a bead of a radius at most.
bead :: Double -> Pointer -> [Part]
bead most it = [ball radius it.x it.y | radius > 0.3]
  where
    radius = most * max (clickable it) (inGlass it)

-- | What glass swells by around the mouse in it, as a part of this body.
swelling :: Double -> Rectangle -> Pointer -> [Part]
swelling much whole it = [Part blur slant place whole | much > 0.05, let Part blur slant place _ = ball (7.5 * much) it.x it.y]

-- | It and glass of the pane that it is over as one drop, if any of it is near that, or it was in it just now, or draws it along.
joined :: Pointer -> [Part] -> Maybe [Part]
joined it glass
    | null glass || it.melted.at > 0.02 || not (near > 0 || neck > 0) = Nothing
    | otherwise = Just ([Part blur slant place (blended own) | Part blur slant place own <- own'] <> [Part blur slant place whole | neck > 0.3, Part blur slant place _ <- filling 1.6 bridge] <> swelling (inGlass it * near) whole it <> glass)
  where
    Part _ _ nearest whole = minimumBy (comparing (apart here . (.place))) glass
    here = Rectangle it.x it.y 0 0
    far = apart here nearest
    near = 1 - smooth 0 10 (minimum (far : [apart part.place other | part <- own', other <- around']))
    own' = shape it
    around' = [place | Part{place} <- glass, apart here place < 50]
    blended own = let of' side = mixed near (side own) (side whole) in Rectangle (of' (.left)) (of' (.top)) (of' (.width)) (of' (.height))
    -- the longer it is, the thinner, until it breaks
    neck = max (inGlass it) (it.holding.at * it.line.at) * (1 - smooth 2 (30 + 60 * it.holding.at) far) * (if far > 0 then 1 else 0)
    bridge =
        let (x, y) = (max nearest.left (min (nearest.left + nearest.width) it.x), max nearest.top (min (nearest.top + nearest.height) it.y))
            (across, down) = ((it.y - y) / far, (x - it.x) / far)
            side by at (x', y') = (x' + by * at * across, y' + by * at * down)
         in [side 1 (8 * neck) (x, y), side 1 (2.5 * neck) (it.x, it.y), side (-1) (2.5 * neck) (it.x, it.y), side (-1) (8 * neck) (x, y)] :: [Point]

-- | The rectangle that all of it is in.
boundsOf :: Pointer -> Rectangle
boundsOf it = around (Rectangle (it.x - 4) (it.y - 4) 8 8 : map (.place) (shape it))

farFrom :: Pointer -> [Part] -> Double
farFrom it = minimum . map (apart (Rectangle it.x it.y 0 0) . (.place))

-- | A shape that bulges towards it, if it is near: what this adds is too thin to be seen, but adds to an edge.
drawnTo :: Pointer -> [Part] -> [Part]
drawnTo it others = [let { square = Rectangle (it.x - wide / 2) (it.y - wide / 2) wide wide } in Part 14 unslanted square square | not (null others), wide > 0.5] <> others
  where
    wide = 23 * (1 - smooth 8 44 (farFrom it others)) * (1 - it.line.at)
