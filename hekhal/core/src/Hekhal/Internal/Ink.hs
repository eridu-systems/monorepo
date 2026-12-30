{-# LANGUAGE StrictData #-}

-- | What a page says that is new, on its way to being print, on whatever it is written: the window, or mercury over it. It is a sheet that is fed out where there is more to write, so its lines slide and none jumps. The ink of the lines that change is one pool, any of which can become any letter of what they are turned into: Hekhal.Native.Pool has it flow there. It is all in the units of the page's pane.
module Hekhal.Internal.Ink (
    Ink,
    Sheet (time, passing, turn, dries),
    Turn (..),
    Was (..),
    Becomes (..),
    Room,
    none,
    saysMore,
    aimed,
    advanced,
    forced,
    resting,
    paceOf,
    sheetOf,
    paneAbove,
    highestOf,
    isAlive,
    roomOf,
    offsetOf,
    offsetAt,
    ruled,
) where

import Control.Monad (guard)
import Data.List (mapAccumL, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Internal.Liquid
import Hekhal.Internal.Native (Leaf (..))
import Hekhal.Scene hiding (Ink, forced)
import Hekhal.Scene qualified as Scene

-- | The last scene, and the sheets that aren't all print yet, by the numbers of their panes.
data Ink = Ink {before :: Maybe (Leaf, Scene), sheets :: Map Int Sheet}

data Sheet = Sheet
    { time :: Double
    , offsets :: Map Int Edge
    -- ^ How far the lines that aren't at their places are from them, down if positive, by their items.
    , passing :: [(Item, Edge)]
    -- ^ Lines that slide out at the top, where they are in the window once they are out, and how far they are from that.
    , turn :: Maybe Turn
    , rules :: Map (Int, Int) Double
    -- ^ When each new hairline begins, by the line at its foot and how far across it is.
    , bends :: Map (Int, Int) (Edge, Edge)
    -- ^ How far the top and the foot of a hairline are from where they are to be.
    , dries :: Double
    -- ^ How long ink takes to set.
    }

-- | The last change whose ink isn't dry: when it was, and until when some of its ink may be alive. Lines become others of the same part. By its item, each line that there was has its part and how far down it was from where it would be now, or, if it goes on as it was, how far down it is now from there. The alive ones are those of which none is print by now. One part may be what somebody types. What a part becomes, and what goes of it, is seen in its room, which is also kept by item until all is dry. What was sent comes from so far below the pane.
data Turn = Turn {number :: Int, begun, until' :: Double, was :: [Was], becomes :: [Becomes], parts :: Map Int (Maybe Int, Double), typed :: Maybe Int, rooms :: [Room], seenIn :: Map Int Room, below :: Double, alive :: ~(Set Int)}

-- | A line that was print, of a part, and how far down it was from where it would be now.
data Was = Was {part :: Int, down :: Double, line :: Item}

-- | What a line's ink is to be, by its item. Without a part, it goes on as it was.
data Becomes = Becomes {part :: Maybe Int, item :: Int, line :: Item}

-- | What is between the lines, by their items, that were there before and still are, if there are any above and below.
type Room = (Maybe Int, Maybe Int)

none :: Ink
none = Ink Nothing Map.empty

print' :: Sheet
print' = Sheet 0 Map.empty [] Nothing Map.empty Map.empty 1

-- | Whether what a pane shows has said something since, and is what was there.
saysMore :: Leaf -> Ink -> Int -> Bool
saysMore leaf now number = or [isSame number before leaf && told /= told' | (before, _) <- maybe [] pure now.before, Just told <- [Map.lookup number leaf.told], Just told' <- [Map.lookup number before.told]]

-- | The first panes are the page's, but the others are what they are for every page.
isSame :: Int -> Leaf -> Leaf -> Bool
isSame number before after = number > 3 || number < 0 || before.number == after.number

-- | The pane of what is scrolled out of another at its top.
paneAbove :: Int -> Maybe Int
paneAbove number = if number `mod` 4 == 1 then Just (number - 1) else Nothing

-- | The scene has changed, with the caret where somebody types. What is come upon by scrolling is print.
aimed :: Double -> Maybe Caret -> Leaf -> Scene -> Ink -> Ink
aimed dries caret leaf scene now = Ink{before = Just (leaf, scene), sheets = Map.filter (not . isDry) (Map.mapMaybeWithKey sheet leaf.told)}
  where
    sheet number _ = do
        (leaf', scene') <- now.before
        pane <- Map.lookup number scene.panes
        pane' <- Map.lookup number scene'.panes
        let old = fromMaybe print' (Map.lookup number now.sheets)
            wide of' = (of'.frame.place.left, of'.frame.place.width)
            -- in another width all of it flows to where it goes there
            isReflowed = number >= 0 && number <= 3 && wide pane /= wide pane'
        if not (isSame number leaf' leaf) || isReflowed && number /= 1
            then Nothing
            else
                Just
                    if isJust (risen (number - 1))
                        then unmoved pane' pane old
                        else if (saysMore leaf now number || isReflowed) && (not (Set.null (sameIn pane' pane)) || akin (written pane) (written pane')) then changed (caret >>= \there -> if there.pane == number then Just there.item else Nothing) (over scene' number) (risen number) pane' (over scene number) pane old{dries} else unmoved pane' pane old
    over from number = paneAbove number >>= (`Map.lookup` from.panes)
    -- what was written on the short sheet of a log and is all at the end of that now, on the sheet as it was
    risen number = do
        guard (number `mod` 4 == 1)
        scene' <- snd <$> now.before
        [pane', slot'] <- traverse (`Map.lookup` scene'.panes) [number, number + 1]
        [pane, slot] <- traverse (`Map.lookup` scene.panes) [number, number + 1]
        let news = reverse (takeWhile ((`Set.notMember` sameIn pane' pane) . fst) (reverse (written pane)))
            without from = filter ((`Set.notMember` sameIn slot' slot) . fst) (written from)
            isSeen (_, line) = line.place.top + line.place.height <= pane.frame.scrolled + pane.frame.place.height + 0.5
        guard (Map.null (wordsIn (without slot)) && akin news (without slot') && all isSeen news)
        Just slot'{items = Map.fromList (without slot')}
    -- it was scrolled, or the cursor went on
    unmoved pane' pane old =
        let isThere item = maybe False (\line -> fmap textOf (Map.lookup item pane'.items) == Just (textOf line)) (Map.lookup item pane.items)
         in old{offsets = Map.filterWithKey (\item _ -> isThere item) old.offsets, turn = if maybe True (all (isThere . (.item)) . (.becomes)) old.turn then old.turn else Nothing, passing = if pane.frame.scrolled == pane'.frame.scrolled then old.passing else []}

textOf :: Item -> [Run]
textOf = \case
    Line{runs} -> runs
    _ -> []

sameIn :: Pane -> Pane -> Set Int
sameIn before after = Map.keysSet (Map.filterWithKey (\item line -> isLine line && maybe False (\old -> isLine old && textOf old == textOf line) (Map.lookup item before.items)) after.items)
  where
    isLine = \case Line{} -> True; _ -> False

-- | With the line that somebody types in, what is above each of the panes, and what was sent.
changed :: Maybe Int -> Maybe Pane -> Maybe Pane -> Pane -> Maybe Pane -> Pane -> Sheet -> Sheet
changed typedIn over' risen pane' over pane now = fed'{bends}
  where
    fed' = now{offsets = Map.filter (not . settled) offsets, passing, turn = turn', rules}
    (olds, news) = (written pane', written pane)
    bottom area = area.top + area.height
    -- a hairline goes on from where it was
    bends = Map.fromList [(foot, (from (.top) fst, from bottom snd)) | (foot@(item, across'), up) <- uprights pane, let foot' = (Map.findWithDefault item item paired, across'), Just up' <- [lookup foot' (uprights pane')], let from end which = bent (end up' - pane'.frame.scrolled + offsetAt now pane' (end up')) (end up - pane.frame.scrolled + offsetAt fed' pane (end up)) (which <$> Map.lookup foot' now.bends)]
    bent was' is' before = let by = maybe 0 (.at) before + was' - is' in if abs by < 0.1 then restingAt 0 else Edge by (maybe 0 (.speed) before) 0 (travelling (abs by) fluid)
    same = sameIn pane' pane
    -- a window's corner may move, and takes what is in it along
    top from line = line.place.top - from.frame.scrolled
    old item = Map.findWithDefault (restingAt 0) item now.offsets

    -- the lines between two that are the same are what those between them were turned into
    between those = snd (foldl' (\(count, found) one@(item, _) -> if Set.member item same then (count + 1, found) else (count, Map.insertWith (flip (<>)) count [one] found)) (0 :: Int, Map.empty) those)
    (between', between'') = (between news, between olds)
    parts = highest <> [(there, Map.findWithDefault [] at between'') | (at, there) <- Map.toList between', at > 0] <> [([], those) | (at, those) <- Map.toList between'', at > 0, Map.notMember at between']
    -- a line that stays may also be beside what changes, as a name is
    rooms = [if null there then roomIn olds those else roomIn news there | (there, those) <- parts]
    roomIn from those = (nearest (Down . foot) [one | one <- staying, foot one < minimum (map head' those) + 0.5], nearest head' [one | one <- staying, head' one > maximum (map foot those) - 0.5])
      where
        staying = [one | one@(item, _) <- from, Set.member item same]
        nearest by ones = fst <$> listToMaybe (sortOn by ones)
        head' (_, line) = line.place.top
        foot (_, line) = bottom line.place
    -- what comes before all of them is come upon, unless something was there: that was changed, or has all gone out at the top
    highest = case (Map.lookup 0 between', Map.lookup 0 between'') of
        (Just there, Just those) -> [(there, if allOut then [] else those)]
        _ -> []
    allOut = case (Map.lookup 0 between', Map.lookup 0 between'') of
        (Just there, Just those) -> not (akin there those)
        _ -> False
    fresh = Set.fromList [item | (there, _) <- parts, (item, _) <- there]
    paired = Map.fromList (concat [pairs there those | (there, those) <- parts])
    pairs there those = case (there, those) of
        ((item, line) : there', (item', line') : those') -> case compare (across line) (across line') of
            EQ -> (item, item') : pairs there' those'
            GT -> pairs there those'
            LT -> pairs there' those
        _ -> []
    across line = round line.place.left :: Int

    -- a new line comes with the one above it
    offsets = Map.fromList (snd (mapAccumL place first news))
    place above (item, line) =
        let from = if Set.member item same then Just item else Map.lookup item paired
            way = case from >>= (`lineIn` pane') of
                Just line' -> fed (top pane' line' - top pane line) (old (fromMaybe item from))
                Nothing -> above
         in (way, (item, way))
    -- what is come upon at the top is on the sheet, too
    first
        | allOut = fed (maximum (0 : [top pane line + line.place.height | (_, line) <- concat (Map.lookup 0 between')])) (restingAt 0)
        | otherwise = fromMaybe (restingAt 0) (listToMaybe [fed (top pane' line' - top pane line) (old item) | (item, line) <- news, Set.member item same, Just line' <- [lineIn item pane']])
    fed by edge = if abs by < 0.01 then edge else edge{at = edge.at + by, goal = 0, spring = travelling (abs (edge.at + by)) feeding{damping = 1}}

    passing = if first.at <= 0.01 then [] else [(raised (first.at - (old' item).at) line, first) | (item, line) <- above', let end = line.place.top + line.place.height - (first.at - (old' item).at), end <= edge]
      where
        old' = maybe (restingAt 0) old
        above' = [(Just item, inPlace pane' line) | (item, line) <- olds, Set.notMember item same] <> [(Nothing, inPlace there line) | Just there <- [over'], (_, line) <- written there] <> [(Nothing, line) | (line, _) <- now.passing]
        edge = maybe (highestOf pane) (.frame.place.top) over

    turn'
        | Set.null fresh && all (null . snd) parts = now.turn
        | otherwise = Just Turn{number = maybe 0 ((+ 1) . (.number)) now.turn, begun = now.time, until' = maximum ([now.time + (if Just part == typed then lasting / typing else lasting) | (part, _) <- zip [0 ..] parts] <> [turn.until' | turn <- maybe [] pure now.turn]), was, becomes, parts = Map.fromList ([(item, (Just part, lower item)) | (part, (_, those)) <- zip [0 ..] parts, (item, _) <- those] <> [(item, (Nothing, line.baseline - line'.baseline)) | (item, line) <- news, Set.member item same, Just line' <- [lineIn item pane']]), typed, rooms, seenIn = Map.fromList [(item, room) | ((there, _), room) <- zip parts rooms, (item, _) <- there] `Map.union` maybe Map.empty (.seenIn) now.turn, below = maybe 0 (\slot -> bottom slot.frame.place - bottom pane.frame.place) risen, alive = Set.fromList (map (.item) becomes)}
    was = [Was part (lower item) line | (part, (_, those)) <- zip [0 ..] parts, (item, line) <- those, not (isAlive now item)] <> [Was (length parts - 1) 0 (inPlace onPane (inPlace slot line)) | Just slot <- [risen], (_, line) <- written slot]
    onPane = let Frame name (Rectangle left up width height) scrolled = pane.frame in pane{frame = Frame name (Rectangle (-left) (-up) width height) (-scrolled)}
    becomes = [Becomes (Just part) item line | (part, (there, _)) <- zip [0 ..] parts, (item, line) <- there] <> [Becomes Nothing item line | (item, line) <- news, Set.member item same, isAlive now item]
    lower item = pane.frame.scrolled - pane'.frame.scrolled + (old item).at
    typed = listToMaybe [part | (part, (there, _)) <- zip [0 ..] parts, any ((== typedIn) . Just . fst) there]
    -- as long as what goes from one corner of it to another takes
    lasting = (1.1 * now.dries + 0.3) / quickness (pane.frame.place.width + maximum (0 : [abs (line.baseline - line'.baseline) | (there, those) <- parts, (_, line) <- there <> those, (_, line') <- there <> those]))

    rules = Map.union (Map.intersection now.rules feet) (Map.map (const now.time) (Map.filterWithKey (\(item, _) _ -> Set.member item fresh && Map.notMember item paired) feet))
    feet = Map.fromList [(foot, ()) | (foot, _) <- uprights pane]

-- | Whether lines were made of others: at least half of their words, or of those of the others, are the same.
akin :: [(Int, Item)] -> [(Int, Item)] -> Bool
akin news olds = 2 * sum (Map.intersectionWith min ones others) >= max 1 (min (sum ones) (sum others))
  where
    (ones, others) = (wordsIn news, wordsIn olds)

wordsIn :: [(Int, Item)] -> Map Text Int
wordsIn those = Map.fromListWith (+) [(word, 1) | (_, line) <- those, run <- textOf line, word <- Text.words run.text]

-- | Where the first line of a pane is in the window: what slides out goes under there.
highestOf :: Pane -> Double
highestOf pane = minimum (pane.frame.place.top + pane.frame.place.height : [(inWindow pane line.place).top | (_, line) <- written pane])

lineIn :: Int -> Pane -> Maybe Item
lineIn item pane = case Map.lookup item pane.items of
    Just line@Line{} -> Just line
    _ -> Nothing

-- | A line where it is in the window.
inPlace :: Pane -> Item -> Item
inPlace pane item = case item of
    Line place baseline markers runs -> Line (inWindow pane place) (baseline + (inWindow pane place).top - place.top) markers [Run (left + pane.frame.place.left) style text lead | Run left style text lead <- runs]
    _ -> item

raised :: Double -> Item -> Item
raised by = \case
    Line (Rectangle left top width height) baseline markers runs -> Line (Rectangle left (top - by) width height) (baseline - by) markers runs
    item -> item

-- | So many seconds later.
advanced :: Double -> Ink -> Ink
advanced seconds now = now{sheets = Map.filter (not . isDry) (Map.map (dried seconds) now.sheets)}

-- | Works out what the next frames need.
forced :: Ink -> ()
forced now = foldr seq () now.sheets

resting :: Ink -> Bool
resting now = Map.null now.sheets

-- | What is written on a pane, unless all of it is print.
sheetOf :: Ink -> Int -> Maybe Sheet
sheetOf now number = Map.lookup number now.sheets

isDry :: Sheet -> Bool
isDry now = Map.null now.offsets && null now.passing && null now.turn && Map.null now.rules && Map.null now.bends

dried :: Double -> Sheet -> Sheet
dried seconds now = now{time, offsets = Map.filter (not . settled) (Map.map slid now.offsets), passing = [(line, there) | (line, edge) <- now.passing, let there = slid edge, there.at > 0.1], turn = if maybe False ((< time) . (.until')) now.turn then Nothing else now.turn, rules = Map.filter (> time - now.dries - 1.5) now.rules, bends = Map.filter (\(top, foot) -> not (settled top && settled foot)) (Map.map (\(top, foot) -> (swung seconds top, swung seconds foot)) now.bends)}
  where
    time = now.time + seconds
    slid edge = let there = swung seconds edge in if edge.goal == edge.at && edge.speed == 0 || settled there then restingAt 0 else there

-- | How many times as fast the ink of a part goes and dries.
paceOf :: Turn -> Int -> Double
paceOf turn part = if turn.typed == Just part then typing else 1

-- | One reads what one types as one types it.
typing :: Double
typing = 5

-- | Whether a line's letters are of the pool, and not print.
isAlive :: Sheet -> Int -> Bool
isAlive now item = maybe False (Set.member item . (.alive)) now.turn

-- | Where a room begins and ends down a pane by now.
roomOf :: Sheet -> Pane -> Room -> (Double, Double)
roomOf now pane (above, below) = (maybe (-1 / 0) (\(at, line) -> at + line.height) (above >>= placed), maybe (1 / 0) fst (below >>= placed))
  where
    placed item = (\line -> (line.place.top + offsetOf now item, line.place)) <$> lineIn item pane

-- | How far down a line is from its place.
offsetOf :: Sheet -> Int -> Double
offsetOf now item = maybe 0 (.at) (Map.lookup item now.offsets)

-- | How far the line at a place down the pane is from there. What is above all of them goes with the first, and what is below with the last.
offsetAt :: Sheet -> Pane -> Double -> Double
offsetAt now pane level
    | Map.null now.offsets = 0
    | otherwise = case span (\(_, line) -> line.place.top <= level + 0.5) (written pane) of
        ([], (item, _) : _) -> of' item
        (above, _) -> maybe 0 (of' . fst) (listToMaybe (reverse above))
  where
    of' = offsetOf now

-- | The hairlines of the gutter.
hairlines :: Pane -> [(Rectangle, Scene.Ink)]
hairlines pane = [(place, ink) | (item, Fill place ink) <- Map.toList (Map.takeWhileAntitone (<= -1000) pane.items), item <= -1000]

-- | The upright ones, by the line at the foot of each and how far across it is.
uprights :: Pane -> [((Int, Int), Rectangle)]
uprights pane = [(foot, place) | (place, _) <- hairlines pane, upright place, Just foot <- [footOf pane place]]

upright :: Rectangle -> Bool
upright place = place.height > 1.5

footOf :: Pane -> Rectangle -> Maybe (Int, Int)
footOf pane place = listToMaybe [(item, round (2 * place.left)) | (item, line) <- written pane, line.place.top <= foot + 1, foot <= line.place.top + line.place.height + 1]
  where
    foot = place.top + place.height

-- | The hairlines as far as they are drawn by now: each goes from the reply, below, up to what it answers, and with them. With each is how much alive it is.
ruled :: Sheet -> Pane -> [(Rectangle, Scene.Ink, Double)]
ruled now pane = concatMap part places
  where
    places = hairlines pane
    part (place, look) = case (meeting (\up -> up.top + up.height), meeting (.top)) of
        _ | upright place -> let (above, below) = endsOf place; high = min (below - above) (drawnOf place - footWide place) in [wet place (Rectangle place.left (below - high) place.width high) | high > 0]
        (Just up, _) -> let wide = min place.width (drawnOf up) in [wet up (Rectangle (place.left + place.width - wide) (snd (endsOf up) - up.height - up.top + place.top) wide place.height) | wide > 0]
        (_, Just up) -> let wide = min place.width (drawnOf up - footWide up - up.height) in [wet up (Rectangle place.left (fst (endsOf up) - up.top + place.top) wide place.height) | wide > 0]
        _ -> [(Rectangle place.left (place.top + offsetAt now pane place.top) place.width place.height, look, 0)]
      where
        wet up it = (it, look, aliveBy up)
        meeting end = listToMaybe [up | (up, _) <- places, upright up, abs (up.left - place.left) < 0.5, abs (end up - place.top) < 1.5]
    endsOf up = let foot = up.top + up.height in (up.top + offsetAt now pane up.top + maybe 0 ((.at) . fst) (bendOf up), foot + offsetAt now pane foot + maybe 0 ((.at) . snd) (bendOf up))
    footWide up = maximum (0 : [place.width | (place, _) <- places, not (upright place), abs (up.left - place.left) < 0.5, abs (up.top + up.height - place.top) < 1.5])
    drawnOf up = maybe 1e9 (\from -> 1800 * (now.time - from)) (begunOf up)
    aliveBy up = max (maybe 0 (\from -> 1 - smooth 0 now.dries (now.time - from - up.height / 1800)) (begunOf up)) (maybe 0 (\(top, foot) -> smooth 0 3 (abs top.at + abs foot.at)) (bendOf up))
    begunOf up = footOf pane up >>= (`Map.lookup` now.rules)
    bendOf up = footOf pane up >>= (`Map.lookup` now.bends)
