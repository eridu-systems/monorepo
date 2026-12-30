-- | What floats over the text: mercury, which joins what it comes near to. A window grows out of the side of what opened it that faces it, hangs on by a neck for as long as it is near, and goes back in when it closes. For a while it leans the way it went. When what is in it says more, it swells to make room. Its edge swells a hair beside a long line, and towards what is near.
module Hekhal.Internal.Mercury (
    Windows,
    none,
    aimed,
    advanced,
    resting,
    growing,
    placeOf,
    carried,
    Layer (..),
    layers,
) where

import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Hekhal.Internal.Liquid
import Hekhal.Scene

-- | What came out of something, by the number of its pane. The places are in the window.
newtype Windows = Windows (Map Int Opened)

-- | Its pane, what it came out of, where it goes, how far out it is, from 0 to 1, how far it leans to the right and down, and by how much its left, top, width and height are from where it goes.
data Opened = Opened {pane :: Pane, from, to :: Rectangle, out :: Edge, lean :: (Double, Double), swell :: [Edge]}

none :: Windows
none = Windows Map.empty

-- | What the scene has comes out, and what it no longer has goes back. A window swells if its pane has said more.
aimed :: (Int -> Bool) -> Scene -> Windows -> Windows
aimed fed scene (Windows before) = Windows (Map.union (Map.mapWithKey opened shown) (Map.map closed before))
  where
    shown = Map.mapMaybe (\pane -> case [(from, place) | Floating place (Just from) <- Map.elems pane.items] of (from, place) : _ -> Just (pane, inWindow pane from, inWindow pane place); [] -> Nothing) scene.panes
    opened number (pane, from, to) =
        let (out, lean, swell) = case Map.lookup number before of
                Just it | it.pane.frame.name == pane.frame.name -> (it.out, it.lean, if fed number then zipWith swelling (zipWith (-) (sides it.to) (sides to)) it.swell else it.swell)
                _ -> (restingAt 0, (0, 0), replicate 4 (restingAt 0))
         in Opened pane from to (Edge out.at out.speed 1 (travelling (wayOf from to) fluid{rate = 90})) lean swell
    sides (Rectangle left top width height) = [left, top, width, height]
    -- of the side that goes furthest
    wayOf one other = maximum (zipWith (\from to -> abs (from - to)) (edges one) (edges other))
    edges (Rectangle left top width height) = [left, top, left + width, top + height]
    swelling by edge = if by == 0 then edge else edge{at = edge.at + by, goal = 0, spring = travelling (abs (edge.at + by)) feeding}
    closed it = Opened it.pane it.from it.to (Edge it.out.at it.out.speed (-0.08) (travelling (wayOf it.from it.to) (Spring 90 1))) it.lean it.swell

advanced :: Double -> Windows -> Windows
advanced seconds (Windows all') = Windows (Map.mapMaybe onward all')
  where
    onward it
        -- it is on its way past where it came from, so that it doesn't creep
        | closes it && out.at <= 0 = Nothing
        | otherwise = Just moved{lean = (leaning fst, leaning snd)}
      where
        out = swung seconds it.out
        moved = Opened it.pane it.from it.to (if there out then restingAt 1 else out) it.lean (map (\edge -> let after = swung seconds edge in if edge.at == edge.goal && edge.speed == 0 || settled after then restingAt 0 else after) it.swell)
        -- a fiftieth of its way, and a quarter of a second later only a third of that
        leaning part = let now = part it.lean * exp (-4 * seconds) + (part (middle (placeNow moved)) - part (middle (placeNow it))) / 50 in if there out && abs now < 0.05 then 0 else max (-3) (min 3 now)
    middle place = (place.left + place.width / 2, place.top + place.height / 2)
    there out = abs (out.at - out.goal) < 0.002 && abs out.speed < 0.05

closes :: Opened -> Bool
closes it = it.out.goal < 0

resting :: Windows -> Bool
resting (Windows all') = all (\it -> it.out.at == it.out.goal && it.out.speed == 0 && it.lean == (0, 0) && all (\edge -> edge.at == 0 && edge.speed == 0) it.swell) all'

-- | Whether a pane is a window that isn't as large as it will be, so that what is written in it reaches over its edges.
growing :: Windows -> Int -> Bool
growing (Windows all') number = any ((/= 1) . (.out.at)) (Map.lookup number all')

-- | Where what a pane shows is by now, if it came out of something.
placeOf :: Windows -> Int -> Maybe Rectangle
placeOf (Windows all') number = placeNow <$> Map.lookup number all'

-- | The scene with what is written in a window that swells where the window's corner is by now.
carried :: Windows -> Scene -> Scene
carried (Windows all') scene = Scene (Map.mapWithKey (\number pane -> maybe pane (`within` pane) (Map.lookup number all')) scene.panes) scene.caret
  where
    within it Pane{frame = Frame{name, place = Rectangle left top width height, scrolled}, items} = case it.swell of
        right : down : _ -> Pane{frame = Frame{name, place = Rectangle (left + right.at) (top + down.at) width height, scrolled}, items}
        _ -> Pane{frame = Frame{name, place = Rectangle left top width height, scrolled}, items}

placeNow :: Opened -> Rectangle
placeNow it = Rectangle (mixed start.left to.left) (mixed start.top to.top) (mixed start.width to.width) (mixed start.height to.height)
  where
    start = facing it.from it.to
    to = case (it.to, map (.at) it.swell) of
        (Rectangle left top width height, [byLeft, byTop, byWidth, byHeight]) -> Rectangle (left + byLeft) (top + byTop) (width + byWidth) (height + byHeight)
        (place, _) -> place
    mixed one other = one + (other - one) * max 0 it.out.at

-- | Where in a rectangle something that goes to another starts: in the middle of the side that faces that, and so far inside that nothing of it is seen.
facing :: Rectangle -> Rectangle -> Rectangle
facing (Rectangle left top width height) other
    | other.top >= top + height = Rectangle (left + 0.3 * width) (top + height - inside) (0.4 * width) 0
    | other.top + other.height <= top = Rectangle (left + 0.3 * width) (top + inside) (0.4 * width) 0
    | other.left >= left + width / 2 = Rectangle (left + width - inside) (top + 0.3 * height) 0 (0.4 * height)
    | otherwise = Rectangle (left + inside) (top + 0.3 * height) 0 (0.4 * height)
  where
    inside = 7

-- | Panes that are drawn together, with their numbers, and the shapes that are under what is written in them.
data Layer = Layer {shapes :: [[Part]], panes :: [(Int, Pane)]}

-- | The panes of the page, and those over it, from the lowest layer up. What floats over something else that floats is in a layer above it, and doesn't join it.
layers :: Scene -> Windows -> ([(Int, Pane)], [Layer])
layers scene (Windows all') = (page, zipWith layer (closing : repeat Map.empty) (stacked over))
  where
    (page, over) = span (null . floats . snd) (Map.toList scene.panes)
    floats pane = [inWindow pane place | Floating place _ <- Map.elems pane.items]
    closing = Map.filterWithKey (\number it -> closes it && Map.notMember number scene.panes) all'
    stacked = \case
        [] -> [[] | not (null closing)]
        first : rest -> reverse (map reverse (foldl' stack [[first]] rest))
    stack found pane = case found of
        here : below | not (or [across < 0 && down < 0 | place <- floats (snd pane), other <- concatMap (floats . snd) here, let (across, down) = gaps place other]) -> (pane : here) : below
        _ -> [pane] : found
    layer gone here = Layer (foldr joined [] (filter (not . null) ([liquid (Just it) (places here) (placeNow it) [] | it <- Map.elems gone] <> concatMap (shapesOf (places here)) here))) (Map.toList (Map.map (.pane) gone) <> here)
    places here = [place | pane <- here, (place, _) <- standing pane]
    -- where each that floats is by now, and what opened it if it is a window
    standing (number, pane) = case Map.lookup number all' of
        Just it -> [(placeNow it, Just it)]
        Nothing -> [(place, Nothing) | place <- floats pane]
    shapesOf others (number, pane) = [liquid opened others (hugging pane (maybe 1 (.out.at) opened) place) (attracted place others <> beside pane place) | (place, opened) <- standing (number, pane)]
    attracted place others = case sortOn (apart place) (filter ((> 0) . apart place) others) of
        nearest : _ -> towards 0.6 place nearest
        [] -> []
    -- a hair narrower than it is, for its lines to swell
    hugging pane much place = if null (beside pane place) then place else place{width = place.width - 0.7 * min 1 much}
    beside pane place = concat [swollen place{width = place.width - 0.7} RightSide (line.top + line.height / 2) line.height (1.4 * smooth 0.15 0.9 (long runs / place.width)) | Line{place = written', runs} <- Map.elems pane.items, let line = inWindow pane written', line.top >= place.top, line.top + line.height <= place.top + place.height, line.left >= place.left, line.left < place.left + place.width]
    -- about how long what is written is
    long runs = sum [0.5 * run.style.size * fromIntegral (Text.length run.text) | run <- runs]
    -- what is near enough to flow together is one shape
    joined one others =
        let (touching, others') = partition (near one) others
         in (one <> concat touching) : others'
    near one other = let (across, down) = gaps (extent one) (extent other) in across < 24 && down < 24
    extent = around . map (.place) :: [Part] -> Rectangle

-- | What floats at a place, which swells by more, and if it is a window, how far out that is, with its neck to what it came out of, which may be a part of another that floats.
liquid :: Maybe Opened -> [Rectangle] -> Rectangle -> [Rectangle] -> [Part]
liquid Nothing _ place swells = metal 9 place <> map (\swell -> Part metalBlur unslanted swell place) swells
liquid (Just it) others place swells = neck whole it.from now <> if min now.width now.height < 1 then [] else map merged (metal (9 + 14 * max 0 (1 - it.out.at)) place) <> map (\swell -> Part metalBlur unslanted swell place) (swells <> leaning)
  where
    now = placeNow it
    whole = case [other | other <- others, let (sideways, over) = gaps it.from other, sideways < -1 && over < -1] of
        other : _ -> other
        [] -> it.from
    -- as it comes out, and goes back in, it is a part of what it comes out of, and mirrors as that does
    merged part = part{body = between (smooth 0 0.35 it.out.at) whole part.body}
    between much one other = Rectangle (mixed one.left other.left) (mixed one.top other.top) (mixed one.width other.width) (mixed one.height other.height) where mixed from to = from + (to - from) * much
    (right, down) = it.lean
    leaning = swollen now (if right > 0 then RightSide else LeftSide) (now.top + now.height / 2) (0.9 * now.height) (abs right) <> swollen now (if down > 0 then Foot else Head) (now.left + now.width / 2) (0.9 * now.width) (abs down)

-- | What is between two that were one, the first of which is a part of a whole, thinner in the middle, until they are too far apart.
neck :: Rectangle -> Rectangle -> Rectangle -> [Part]
neck whole one other
    | thick < 2 || far <= 0 = []
    | down > 0 = [piece part (Rectangle left (start one.top one.height other.top + down * at) wide (down / pieces)) | (at, part, high) <- parts, let (middle, middle') = middles one.left one.width other.left other.width, let (left, wide) = inside part (whole.left, whole.width) (other.left, other.width) (along middle middle' part) high]
    | otherwise = [piece part (Rectangle (start one.left one.width other.left + across * at) top (across / pieces) tall) | (at, part, high) <- parts, let (middle, middle') = middles one.top one.height other.top other.height, let (top, tall) = inside part (whole.top, whole.height) (other.top, other.height) (along middle middle' part) high]
  where
    (across, down) = gaps one other
    far = apart one other
    -- as thick as what it came out of and a little more, for it is wider where it meets them
    thick = (1 - smooth 14 38 far) * min 32 (1.6 * if down > 0 then min one.width other.width else min one.height other.height)
    pieces = 8
    parts = [(index / pieces, part, thick * (1 - 0.6 * smooth 6 38 far * sin (pi * part)) + 22 * smooth 0 6 far * (1 - smooth 14 38 far) * (2 * part - 1) ^ (2 :: Int)) | index <- [0 .. pieces - 1], let part = (index + 0.5) / pieces]
    along from to part = from + (to - from) * part
    -- no wider than the bodies, whose edges it would push out
    inside part (from, long) (from', long') middle high = let (low, up) = (along from from' part + rim long long', along (from + long) (from' + long') part - rim long long'); first = max low (middle - high / 2) in (first, max 0 (min up (middle + high / 2) - first))
    rim long long' = min 5 (min long long' / 4)
    -- from one body to the other
    piece part place = Part metalBlur unslanted place (Rectangle (along whole.left other.left part) (along whole.top other.top part) (along whole.width other.width part) (along whole.height other.height part))
    start from size from' = if from' >= from + size then from + size else from - (if down > 0 then down else across)
    -- the middle of each, or as near to the other's as it reaches
    middles from size from' size' = let within start' long at = max (start' + min long thick / 2) (min (start' + long - min long thick / 2) at); middle = from + size / 2; middle' = within from' size' middle in (within from size middle', middle')
