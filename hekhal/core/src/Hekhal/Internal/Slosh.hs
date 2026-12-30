{-# LANGUAGE StrictData #-}

-- | How the glass of a scene gets to where it is. Something draws it there, faster and faster, and the glass comes after: its front first, and its back last, so that it is drawn out on the way. It is as large as it was until it arrives, and only then spreads into its place. Glass is never added or taken away on the way, but divided among the lines it goes to. There is one glass: it flies from pane to pane, too.
module Hekhal.Internal.Slosh (
    Slosh,
    still,
    aimed,
    crossed,
    advanced,
    resting,
    bodies,
    flying,
    poured,
) where

import Data.Array.ST (newArray_, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, (!))
import Data.Foldable (for_)
import Data.List (maximumBy, minimumBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Data.Set (Set)
import Data.Text (Text)
import Hekhal.Internal.Dent (glassIn)
import Hekhal.Internal.Liquid
import Hekhal.Scene

-- | The glass by the numbers of its pane and item, and the names of all panes there were.
data Slosh = Slosh {flows :: Map (Int, Int) Flow, names :: Map Int Text}

-- | Glass in a pane of this name with its content at this place in the window, where it goes, and what is on its way there: nothing, once it is there. It may come from another pane.
data Flow = Flow {name :: Text, corner :: (Double, Double), places :: [Rectangle], drops :: [Drop], away :: Bool}

-- | The glass of a line: where its nodes are, how fast, and the rates of their springs, which are all damped by as much, the form it had when it set out, how far to the right and down that has been drawn since, the place where it goes, and how much of that form it has taken, from 0 to 1.
data Drop = Drop {spots, speeds, rates, form :: Nodes, damping :: Double, right, down :: Edge, place :: Rectangle, landed :: Edge}

-- | A number for each node of a line's glass, from the left: where they are across, then its top there, and then its bottom. They are plain numbers, for when a page flows there are many.
type Nodes = UArray Int Double

made :: (Int -> Double) -> Nodes
made number = runSTUArray do
    nodes <- newArray_ (0, 3 * count - 1)
    for_ [0 .. 3 * count - 1] \index -> writeArray nodes index (number index)
    pure nodes
{-# INLINE made #-}

-- | How many nodes there are.
count :: Int
count = stretches + 1

-- | How many stretches there are between the nodes.
stretches :: Int
stretches = 6

still :: Slosh
still = Slosh Map.empty Map.empty

-- | On its way to where the scene has it. What wasn't there before is there at once. If the page has said more, glass that is where it was in the window has stayed on its line, though the page was fed out above it.
aimed :: (Int -> Bool) -> Scene -> Slosh -> Slosh
aimed fed scene before = Slosh (Map.mapWithKey flowOf shown) names
  where
    names = Map.map (.frame.name) scene.panes
    shown = Map.fromList [((number, item), (pane.frame.name, (pane.frame.place.left, pane.frame.place.top - pane.frame.scrolled), glassIn pane places)) | (number, pane) <- Map.toList scene.panes, (item, Glass places) <- Map.toList pane.items]
    goesOn (number, _) flow = Map.lookup number names == Just flow.name
    flowOf key (name, corner, places) = case Map.lookup key before.flows of
        Just flow
            | flow.name == name, flow.places == places -> flow{corner}
            | fed (fst key), flow.name == name, let there = carried corner flow, near there.places places -> there{corner, places}
            | flow.name == name, not (null flow.places), not (null places) -> flow{corner, places, drops = divided flow places}
        _ -> case [from | (key', from) <- Map.toList before.flows, Map.notMember key' shown, not (null from.places), goesOn key' from || Map.lookup (fst key) before.names == Just name] of
            from : _ | not (null places) -> let there = carried corner from in there{name, corner, places, drops = divided there places, away = True}
            _ -> Flow name corner places [] False
    near ones others = length ones == length others && and (zipWith (\one other -> abs (one.left - other.left) < 0.5 && abs (one.top - other.top) < 0.5 && abs (one.width - other.width) < 0.5 && abs (one.height - other.height) < 0.5) ones others)

-- | The scene has another branch of what it had, and the glass is where it was in the window, from where it goes on.
crossed :: Scene -> Slosh -> Slosh
crossed scene before = Slosh (Map.mapWithKey over before.flows) (Map.union (Map.map (.frame.name) scene.panes) before.names)
  where
    over (number, _) flow = case Map.lookup number scene.panes of
        Just Pane{frame} -> let corner = (frame.place.left, frame.place.top - frame.scrolled) in (carried corner flow){name = frame.name, corner, away = fst corner /= fst flow.corner}
        Nothing -> flow

-- | Glass as it is in a pane whose content is elsewhere.
carried :: (Double, Double) -> Flow -> Flow
carried (x, y) flow = flow{places = map shifted flow.places, drops = map (\it -> it{spots = by it.spots, form = by it.form, place = shifted it.place}) flow.drops}
  where
    (right, down) = (fst flow.corner - x, snd flow.corner - y)
    shifted (Rectangle left top width height) = Rectangle (left + right) (top + down) width height
    by nodes = made \index -> nodes ! index + (if index < count then right else down)

-- | Each drop goes to the place that is nearest to it. To a place that none goes to goes one of those that share another, in their order, or else a slice of the nearest drop. So there are never more drops than there were places at once, however often they are sent elsewhere on their way.
divided :: Flow -> [Rectangle] -> [Drop]
divided flow places = [sent (null flow.drops) (around (map placeNow sources)) (around places) (pulling pairs) drop' place | (drop', place) <- pairs]
  where
    targets from = [to | (from', to) <- ways, from' == from]
    origins to = [from | (from, to') <- ways, to' == to]
    -- which of how many slices it is
    nth one those = (length (filter (< one) those), length those)
    sources = map (\it -> it{form = made (drawnTo it)}) (if null flow.drops then map dropAt flow.places else flow.drops)
    ways = sortOn snd ([(from, Map.findWithDefault to from moved') | (from, to) <- direct] <> [(nearest place (map (.place) sources), to) | (to, place) <- drop (length spare) empty])
    direct = [(index, nearest source.place places) | (index, source) <- zip [0 ..] sources]
    staying = Map.fromListWith min [(to, (farFrom (places !! to) (sources !! from).place, from)) | (from, to) <- direct]
    spare = [from | (from, to) <- direct, fmap snd (Map.lookup to staying) /= Just from]
    empty = [(to, place) | (to, place) <- zip [0 ..] places, Map.notMember to staying]
    moved' = Map.fromList (zip spare (map fst empty))
    nearest to = fst . minimumBy (comparing (farFrom to . snd)) . zip [0 :: Int ..]
    -- what stands side by side, as in a row of a log, is as high up as what is beside it
    farFrom one other = abs (middle one - middle other) + max 0 (max one.left other.left - min (one.left + one.width) (other.left + other.width))
    middle place = place.top + place.height / 2
    pairs = [(sliceOfDrop (nth to (targets from)) (sources !! from), sliceOfPlace (nth from (origins to)) (places !! to)) | (from, to) <- ways]

-- | How fast glass on its way to places is drawn at each place across and down: where a line gets longer or shorter the most, all that is near is drawn thin or thick, and swings back.
pulling :: [(Drop, Rectangle)] -> Double -> Double -> Double
pulling pairs = \x y -> strength * exp (-sqrt ((x - fromX) * (x - fromX) + (y - fromY) * (y - fromY)) / 250)
  where
    strength = 180 * by / (abs by + 30)
    (by, fromX, fromY) = maximumBy (comparing (\(change, _, _) -> abs change)) (concatMap ends pairs)
    ends (it, place) = let now = placeNow it; middle = place.top + place.height / 2 in [(now.left - place.left, place.left, middle), (place.left + place.width - now.left - now.width, place.left + place.width, middle)]

type Slice = (Int, Int)

sliceOfPlace :: Slice -> Rectangle -> Rectangle
sliceOfPlace (index, slices) (Rectangle left top width height) = let high = height / fromIntegral slices in Rectangle left (top + high * fromIntegral index) width high

sliceOfDrop :: Slice -> Drop -> Drop
sliceOfDrop (index, slices) it
    | slices == 1 = it
    | otherwise = it{spots = sliced it.spots, speeds = sliced it.speeds, form = sliced it.form}
  where
    sliced nodes = made \number -> case number `divMod` count of
        (0, node) -> nodes ! node
        (side, node) -> mixed (fromIntegral (index + side - 1) / fromIntegral slices) (nodes ! (count + node)) (nodes ! (2 * count + node))

mixed :: Double -> Double -> Double -> Double
mixed part from to = from + (to - from) * part

dropAt :: Rectangle -> Drop
dropAt place = Drop (made (nodeOf place)) (made (const 0)) (made (const 1)) (made (nodeOf place)) 1 (restingAt 0) (restingAt 0) place (restingAt 1)

-- | The numbers of the nodes of glass that rests at a place.
nodeOf :: Rectangle -> Int -> Double
nodeOf (Rectangle left top width height) index
    | index < count = left + width * fromIntegral index / fromIntegral stretches
    | index < 2 * count = top
    | otherwise = top + height

placeNow :: Drop -> Rectangle
placeNow it = spanned it.spots

spanned :: Nodes -> Rectangle
spanned nodes = Rectangle left top (most max 0 - left) (most max 2 - top)
  where
    (left, top) = (most min 0, most min 1)
    most :: (Double -> Double -> Double) -> Int -> Double
    most of' side = go (nodes ! (side * count)) 1
      where
        go found node
            | node == count = found
            | otherwise = go (of' found (nodes ! (side * count + node))) (node + 1)

-- | Where a node of a drop is drawn to by now.
drawnTo :: Drop -> Int -> Double
drawnTo it index = mixed it.landed.at (it.form ! index + (if index < count then it.right.at else it.down.at)) (nodeOf it.place index)

-- | The least way to the right and down after which one rectangle is within the other, or the other within it.
wayTo :: Rectangle -> Rectangle -> (Double, Double)
wayTo one other = (least one.left one.width other.left other.width, least one.top one.height other.top other.height)
  where
    least from size from' size'
        | start * end <= 0 = 0
        | abs start < abs end = start
        | otherwise = end
      where
        (start, end) = (from' - from, from' + size' - from - size)

-- | A drop on its way to its place, where all of the glass goes from the first rectangle to the second, and is pulled so fast at each place across and down. What was at rest goes a little too far. What gets another place on its way doesn't, for it would turn back at each.
sent :: Bool -> Rectangle -> Rectangle -> (Double -> Double -> Double) -> Drop -> Rectangle -> Drop
sent calm start end pull it place = it{speeds = made pulled, rates = made rate, damping = if calm then fluid.damping else 1, right = lead it.right toX, down = lead it.down toY, place, landed = Edge 0 0 0 (travelling way (Spring 100 1))}
  where
    (toX, toY) = wayTo (spanned it.form) place
    lead before to = Edge 0 before.speed to (travelling way (Spring 120 1))
    -- where all of it goes, or where it gets longer
    (allX, allY) = case wayTo start end of
        (0, 0) -> (end.left + end.width / 2 - start.left - start.width / 2, end.top + end.height / 2 - start.top - start.height / 2)
        there -> there
    way = max 1 (sqrt (allX * allX + allY * allY))
    (byX, byY) = (allX / way, allY / way)
    -- how far in front of the middle something ends in all of it, from -1 to 1. It alone decides the rate, so that what ends together stays together
    sideways goal = byX * across' goal
    across' goal = 2 * (goal - end.left) / max 1 end.width - 1
    upwards goal = 2 * (goal - end.top) / max 1 end.height - 1
    -- twice as fast as all that flows, as it only comes after what draws it. The middle is furthest in front, and at the back furthest behind. What goes far is fast, and would be drawn out too long
    rate index = 2 * (travelling way fluid).rate * (1 + stretchy * min 1 (120 / way) * (if index < count then sideways goal else let middle = across' x in byY * upwards goal * (0.6 + 0.4 * (1 - middle * middle))))
      where
        goal = nodeOf place index
        x = nodeOf place (index `mod` count)
    -- not where all of it goes up or down
    pulled index
        | index < count = it.speeds ! index
        | otherwise = let goal = nodeOf place index in it.speeds ! index - (1 - abs byY) * upwards goal * quickness way * pull (nodeOf place (index `mod` count)) goal

-- | So many seconds later, given the room there is by then in a pane that grows, by its number. Glass goes no further into it than that.
advanced :: (Int -> Maybe Rectangle) -> Double -> Slosh -> Slosh
advanced room seconds now = now{flows = Map.mapWithKey (\(number, _) flow -> onward (within' flow <$> room number) seconds flow) now.flows}
  where
    within' flow (Rectangle left top width height) = Rectangle (left - fst flow.corner) (top - snd flow.corner) width height

onward :: Maybe Rectangle -> Double -> Flow -> Flow
onward room seconds flow
    | null flow.drops = flow
    | all there later = flow{drops = [], away = False}
    -- one that nothing looks at yet doesn't keep all that it was
    | otherwise = foldr seq flow{drops = later} later
  where
    -- what the springs follow moves too, so they take small steps
    steps = max 1 (ceiling (seconds * 240)) :: Int
    later = map (\it -> iterate (moved room (seconds / fromIntegral steps)) it !! steps) flow.drops
    there it = all (\index -> settled (Edge (it.spots ! index) (it.speeds ! index) (nodeOf it.place index) (Spring 1 1))) [0 .. 3 * count - 1]

moved :: Maybe Rectangle -> Double -> Drop -> Drop
moved room seconds it = led{spots = made ((.at) . swings), speeds = made ((.speed) . swings)}
  where
    swings index = swung seconds (Edge (it.spots ! index) (it.speeds ! index) (drawnTo led index) (Spring (it.rates ! index) it.damping))
    led = it{right = swung seconds it.right{goal = toX}, down = swung seconds it.down{goal = toY}, landed = swung seconds (if arrives then it.landed{goal = 1} else it.landed)}
    (toX, toY) = wayTo (spanned it.form) there
    there = maybe it.place (common it.place) room
    arrives = there.width > it.place.width - 2 && there.height > it.place.height - 2 && let left edge to = (to - edge.at) ^ (2 :: Int) in left it.right toX + left it.down toY < 25

-- | What two rectangles have in common, or the place in the second that is nearest to the first.
common :: Rectangle -> Rectangle -> Rectangle
common one other = Rectangle left top (right - left) (bottom - top)
  where
    (left, right) = (across one.left, across (one.left + one.width))
    (top, bottom) = (down one.top, down (one.top + one.height))
    across = max other.left . min (other.left + other.width)
    down = max other.top . min (other.top + other.height)

resting :: Slosh -> Bool
resting now = all (null . (.drops)) now.flows

-- | The glass of an item, by the numbers of its pane and its own.
bodies :: Slosh -> Map (Int, Int) [Part]
bodies now = Map.map shapeOf now.flows

-- | The glass that is on its way from another pane.
flying :: Slosh -> Set (Int, Int)
flying now = Map.keysSet (Map.filter (.away) now.flows)

-- | The faster it is, the rounder.
shapeOf :: Flow -> [Part]
shapeOf flow
    | null flow.drops = poured flow.places
    | otherwise = let fast = speedOf flow.drops in slanted (1 + fast / (fast + 1200)) (concatMap stretched flow.drops)
  where
    stretched it = [stretch it.spots node | node <- [0 .. stretches - 1]]
    stretch spots node = (Rectangle left top (spots ! (node + 1) - left) (bottom - top), (spots ! (count + node + 1) - top, spots ! (2 * count + node + 1) - bottom))
      where
        (left, top, bottom) = (spots ! node, spots ! (count + node), spots ! (2 * count + node))

-- | How fast glass goes up or down as a whole.
speedOf :: [Drop] -> Double
speedOf drops = abs (sum [high * speed | (high, speed) <- nodes]) / max 0.01 (sum (map fst nodes))
  where
    nodes = [(it.spots ! bottom - it.spots ! top, (it.speeds ! top + it.speeds ! bottom) / 2) | it <- drops, top <- [count .. 2 * count - 1], let bottom = top + count]

-- | What rests.
poured :: [Rectangle] -> [Part]
poured = tense 1
