-- | A body in a window: what is in sight of it, and where each part of it is scrolled to. A part stays where it is as things come and go above it, and one that is at its end stays at the end as it grows. What there is to write on at the end of a log stays in sight, on a short sheet that the log goes under.
module Hekhal.Internal.Layout.Space (
    Space (..),
    Sight (..),
    Placed (..),
    space,
    lineOf,
    overhang,
    showing,
    extentWithin,
    sized,
    scrolledBy,
    scrolledToEnd,
    hung,
    footed,
    footOf,
    scrolls,
    scrolledTo,
    revealed,
    isAtEnd,
    sheetsOf,
    paned,
    areaAt,
    areaOf,
    inSight,
    nextTo,
    itemsIn,
    scene,
) where

import Data.Foldable (toList)
import Data.List (find, isPrefixOf, mapAccumL)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Hekhal.Internal.Body (Body (..), Way (..))
import Hekhal.Internal.Layout.Document (baseStyle, columnGap, lineHeight, moved)
import Hekhal.Internal.Layout.Lines (TextLine (..), bottom, itemsOf, linesOf)
import Hekhal.Internal.Layout.Node
import Hekhal.Internal.Shape (Fonts)
import Hekhal.Scene (Caret, Frame (..), Item (..), Pane (..), Rectangle (..), Scene (..))

-- | What was scrolled away is still seen for so much above the window, where something is over it. What is out of sight is drawn for so much beyond an area. What there is to write on has a sheet of its own, or not.
data Space = Space {fonts :: Fonts, size :: Double, overlaid, margin :: Double, hasSheets :: Bool, extent :: (Double, Double), root :: Node, changes :: Int, areas :: [(Area, Sight)]}

-- | What is in sight of an area: the scroll, the units that are, and the number of the next item that comes into it.
data Sight = Sight {scroll :: Scroll, scrolled :: Double, placed :: [Placed], next :: Int}

-- | At the end, or with the top of a unit so far above the top of the area, and at most so much room above the first of all. One that hangs is so for as long as all that comes after it is in sight, with room under the end for what comes next.
data Scroll = AtEnd | From Path Double Double | Hung Path Double

-- | A unit, its top in its pane, and the number of its first item.
data Placed = Placed {path :: Path, top :: Double, number :: Int, pieces :: [Piece]}

-- | An empty window, for prose of a size.
space :: Fonts -> Double -> Space
space fonts size = Space{fonts, size, overlaid = 0, margin = 0, hasSheets = True, extent = (0, 0), root = renew fonts size Nothing (Many (Under Nothing) []), changes = 0, areas = []}

showing :: Body -> Space -> Space
showing body before = settled before{root = renew before.fonts before.size (Just before.root) body, changes = before.changes + 1}

-- | How wide and high it is where it has no more than so much.
extentWithin :: Double -> Double -> Space -> (Double, Double)
extentWithin width height now = (wide + 2 * overhang, heightIn (Rectangle 0 0 wide height) now.root)
  where
    wide = max 0 (min (width - 2 * overhang) now.root.natural)

sized :: Double -> Double -> Space -> Space
sized width height before = settled before{extent = (width, height)}

settled :: Space -> Space
settled now = now{areas = [(area, look (sinks area) area (anchored area <$> Map.lookup area.path sights)) | area <- arrange now.fonts now.size now.hasSheets inside now.root]}
  where
    (width, height) = now.extent
    inside = Rectangle overhang 0 (max 0 (width - 2 * overhang)) height
    sights = Map.fromList [(area.path, sight) | (area, sight) <- now.areas] :: Map Path Sight
    -- where the unit that it is scrolled to is gone, it goes by the first of the others in sight that isn't
    anchored area sight = case sight.scroll of
        From path _ room
            | not (isThere path)
            , unit : _ <- filter (isThere . (.path)) sight.placed ->
                sight{scroll = From unit.path (sight.scrolled - unit.top) room}
        Hung path _ | not (isThere path) -> sight{scroll = AtEnd}
        _ -> sight
      where
        isThere = not . null . unitsOf area.path area.flow

-- | How high a line of prose is.
lineOf :: Space -> Double
lineOf now = lineHeight now.fonts (baseStyle now.size)

-- | Whether what doesn't fill an area is at its bottom, as in a log.
sinks :: Area -> Bool
sinks area = isJust area.entries

-- | The room at each side of an area for the punctuation that hangs out of it.
overhang :: Double
overhang = 1

isAtEnd :: Sight -> Bool
isAtEnd sight = case sight.scroll of
    AtEnd -> True
    Hung _ _ -> True
    From _ _ _ -> False

-- | The area that is over any other at a place in the window.
areaAt :: Double -> Double -> Space -> Maybe (Area, Sight)
areaAt left top now = find (inside . fst) (reverse now.areas)
  where
    inside Area{place, edge} = left >= place.left && left < place.left + place.width && top >= fromMaybe place.top edge && top < place.top + place.height

-- | The area that a path is in.
areaOf :: Path -> Space -> Maybe (Area, Sight)
areaOf path now = find ((`isPrefixOf` path) . (.path) . fst) now.areas

-- | The areas that are read as one: the short sheet of a log and that, or an area alone.
sheetsOf :: Area -> Space -> NonEmpty Area
sheetsOf area now = fromMaybe (pure area) (NonEmpty.nonEmpty [other | (other, _) <- now.areas, area.path `isPrefixOf` other.path || other.path `isPrefixOf` area.path])

-- | Scrolls the area of a path, down if positive.
scrolledBy :: Path -> Double -> Space -> Space
scrolledBy path by = scrolling path \sight -> (\first -> From first.path (sight.scrolled - first.top + by) (max 0 (first.top - sight.scrolled))) <$> listToMaybe sight.placed

scrolledToEnd :: Path -> Space -> Space
scrolledToEnd path = scrolling path (const (Just AtEnd))

-- | What is at the top of each area, and how far down, unless the area is at its end.
scrolls :: Space -> [(Path, Maybe Double)]
scrolls now = [(unit.path, case sight.scroll of AtEnd -> Nothing; _ -> Just (unit.top - sight.scrolled)) | (_, sight) <- now.areas, unit <- take 1 sight.placed]

scrolledTo :: Path -> Maybe Double -> Space -> Space
scrolledTo unit top now = case top of
    Just down -> hung unit down now
    Nothing -> maybe now (\(area, _) -> scrolledToEnd area.path now) (areaOf unit now)

-- | With the top of a unit so far down its area. It hangs there if all that comes after it has room.
hung :: Path -> Double -> Space -> Space
hung unit top now = case areaOf unit now of
    Nothing -> now
    Just (area, _) -> let to scroll = scrolling area.path (const (Just scroll)) now; hanging = to (Hung unit (-top)) in if any (isHanging . snd) (areaOf unit hanging) then hanging else to (From unit (-top) area.place.height)
  where
    isHanging sight = case sight.scroll of
        Hung _ _ -> True
        _ -> False

-- | With the foot of a part of an area so far down that.
footed :: Path -> Double -> Space -> Space
footed path down now = case areaOf path now of
    Just (area, _) | (unit, pieces) : _ <- unitsOfBackwards area.path area.flow path -> hung unit (down - heightOf pieces) now
    _ -> now

-- | How far down an area the foot of a part of it is, in sight or not.
footOf :: Area -> Sight -> Path -> Maybe Double
footOf area sight path = foot <$> listToMaybe sight.placed
  where
    foot first
        | order path first.path == LT = first.top - sight.scrolled - high (takeWhile ((/= first.path) . fst) (dropWhile isUpTo (from path)))
        | otherwise = first.top - sight.scrolled + high (takeWhile isUpTo (from first.path))
    isUpTo (unit, _) = path `isPrefixOf` unit || order unit path == LT
    from there = snd (split area.path area.flow there)
    high = sum . map (heightOf . snd)
    order = readingOrder area.path area.flow

scrolling :: Path -> (Sight -> Maybe Scroll) -> Space -> Space
scrolling path to now = now{areas = map scroll now.areas}
  where
    scroll (area, sight)
        | area.path == path, Just scrolled <- to sight = (area, look (sinks area) area (Just sight{scroll = scrolled}))
        | otherwise = (area, sight)

-- | Scrolls the area that a line is in no further than it takes to have the line in sight, and in a log a gap more.
revealed :: TextLine -> Space -> Space
revealed line now = case areaOf line.unit now of
    Nothing -> now
    Just (area, _) -> scrolling area.path (to area) now
  where
    to area sight
        | Just unit <- find ((== line.unit) . (.path)) sight.placed =
            let above = unit.top - sight.scrolled in if above + line.place.top < 0 then toTop area else if above + bottom line > area.place.height then toBottom area else Nothing
        | Just first <- listToMaybe sight.placed, readingOrder area.path area.flow line.unit first.path == LT = toTop area
        | otherwise = toBottom area
    toTop area = Just (From line.unit (line.place.top - margin area) 0)
    toBottom area = Just (From line.unit (bottom line + margin area - area.place.height) 0)
    margin area = if sinks area then columnGap now.size else 0

-- | The lines that are wholly in sight of an area, each with how far below its top it is.
inSight :: Area -> Sight -> [(Double, TextLine)]
inSight area sight = [(top, line) | unit <- sight.placed, line <- linesOf (unit.path, unit.pieces), let top = unit.top - sight.scrolled + line.place.top, top > -0.5, top + line.place.height < area.place.height + 0.5]

-- | What is in sight of an area, given whether it sinks, and what was before.
look :: Bool -> Area -> Maybe Sight -> Sight
look sinking area before = Sight{scroll, scrolled, placed, next}
  where
    high = area.place.height
    -- a view that showed nothing was nowhere, neither at its start nor at its end
    (atEnd, shown) = case before of
        Just Sight{scroll = AtEnd, placed = _ : _} -> (True, end)
        Just Sight{scroll = From path above room} -> from path above room
        Just Sight{scroll = Hung path above, placed = _ : _} -> (True, fromMaybe end (hanging path above))
        _ | sinking -> (True, end)
        _ -> from area.path 0 0
    scroll = case shown of
        (path, top, _) : _ | not atEnd -> From path (-top) (max 0 top)
        (path, top, _) : _ | Just Sight{scroll = Hung was above} <- before, isJust (hanging was above) -> Hung path (-top)
        _ -> AtEnd

    end = let found = endOf high area in if sinking then [(path, top + max 0 (high - bottomOf found), pieces) | (path, top, pieces) <- found] else found
    bottomOf found = maximum (0 : [top + heightOf pieces | (_, top, pieces) <- found])

    -- each unit with its top from the top of the area, and whether the last of all is wholly in sight
    from path above room
        | not (fits reached' below) = (False, reached')
        | start < 0 || sinking = (True, end)
        | otherwise = (True, reached')
      where
        (start, reached', below) = reaching (min room) path above
    hanging path above = let (_, reached, below) = reaching id path above in if fits reached below then Just reached else Nothing
    fits reached below = null below && bottomOf reached < high + 0.01
    -- where the first is, those that are in sight, and those after them, given where the first goes if there is room above it
    reaching first path above = (start, dropWhile (\(_, top, pieces) -> top + heightOf pieces <= 0) reached, below)
      where
        (earlier, later) = split area.path area.flow path
        (start, pulled) = pull first (-above) [] earlier
        (reached, below) = span (\(_, top, _) -> top < high) (stacked start (pulled <> later))
    pull first top found = \case
        unit@(_, pieces) : more | top > 0 -> pull first (top - heightOf pieces) (unit : found) more
        _ -> (first top, found)

    -- a unit that was in sight stays where it was in the pane, and the pane scrolls
    known = Map.fromList [(unit.path, unit) | unit <- maybe [] (.placed) before]
    scrolled = fromMaybe 0 (listToMaybe [unit.top - top | (path, top, _) <- shown, Just unit <- [Map.lookup path known]])
    (next, placed) = mapAccumL (numberedAs (Map.elems known)) (maybe 0 (.next) before) [Placed{path, top = fromTop + scrolled, number = 0, pieces} | (path, fromTop, pieces) <- shown]

-- | A unit with the number that it had among others, or else the next that is unused.
numberedAs :: [Placed] -> Int -> Placed -> (Int, Placed)
numberedAs others unused Placed{path, top, pieces} = case find ((== path) . (.path)) others of
    Just unit | length (itemsOf unit.pieces) == count -> (unused, Placed{path, top = if abs (top - unit.top) < 0.01 then unit.top else top, number = unit.number, pieces})
    _ -> (unused + count, Placed{path, top, number = unused, pieces})
  where
    count = length (itemsOf pieces)

-- | The units at the end of an area that are in sight in so much height, each with its top from the top of that.
endOf :: Double -> Area -> [(Path, Double, [Piece])]
endOf high area = let (tall, found) = gather 0 [] (backwards area.path area.flow) in stacked (min 0 (high - tall)) found
  where
    gather tall found = \case
        unit@(_, pieces) : more | tall < high -> gather (tall + heightOf pieces) (unit : found) more
        _ -> (tall, found)

stacked :: Double -> [(Path, [Piece])] -> [(Path, Double, [Piece])]
stacked start found = zipWith (\top (path, pieces) -> (path, top, pieces)) (scanl (+) start (map (heightOf . snd) found)) found

-- | The items of what is in sight, by number, placed in the pane.
itemsIn :: Sight -> [(Int, Item)]
itemsIn sight = [(unit.number + number, moved 0 unit.top item) | unit <- sight.placed, (number, item) <- itemsOf unit.pieces]

-- | The units next to those in sight, at both ends and so far, and where they are.
nextTo :: Double -> Area -> Sight -> [(Double, [Piece])]
nextTo far area sight = earlier <> later
  where
    earlier = concat [takeWhile (\(start, pieces) -> start + heightOf pieces > sight.scrolled - far) (zip (drop 1 (scanl (-) unit.top (map heightOf before))) before) | unit <- take 1 sight.placed, let before = map snd (fst (split area.path area.flow unit.path))]
    later = concat [takeWhile ((< sight.scrolled + area.place.height + far) . fst) (zip (scanl (+) (unit.top + heightOf unit.pieces) (map heightOf after)) after) | unit <- take 1 (reverse sight.placed), let after = map snd (drop 1 (snd (split area.path area.flow unit.path)))]

-- | How much of an area is below what is in sight of it, as far as a length.
hiddenIn :: Double -> Area -> Sight -> Double
hiddenIn far area sight = case reverse sight.placed of
    [] -> 0
    unit : _ -> max 0 (min far (last (takeUntil (>= far) (scanl (+) (unit.top + heightOf unit.pieces - sight.scrolled - area.place.height) (map (heightOf . snd) (drop 1 (snd (split area.path area.flow unit.path))))))))
  where
    takeUntil isEnough heights = let (short, enough) = break isEnough heights in short <> take 1 enough

-- | The areas, each with the number of its pane. The short sheet of a log is the pane after that.
paned :: Space -> [(Int, (Area, Sight))]
paned now = snd (mapAccumL numberOf 1 now.areas)
  where
    numberOf next one@(area, _) = if isJust area.edge then (next, (next + 1, one)) else (next + 4, (next, one))

-- | What is in sight, drawn area by area.
scene :: (Area -> Sight -> [(Int, Item)]) -> Maybe Caret -> Space -> Scene
scene draw caret now = Scene{panes = Map.fromList (concatMap paneOf (paned now)), caret}
  where
    paneOf (number, (area, sight)) =
        [(number - 1, scrolledAway) | now.overlaid > 0, area.place.top <= 0]
            <> [(number, Pane{frame = Frame{name = "", place = Rectangle (left - overhang) top (width + 2 * overhang) height, scrolled = sight.scrolled}, items = Map.fromList ([(-400, item) | item <- toList edge] <> [(item, moved overhang 0 (held what)) | (item, what) <- drawn <> zip [sight.next ..] outside, within what])})]
      where
        Rectangle left top width height = area.place
        drawn = draw area sight
        -- not where another area is
        (over, under) = (if top <= 0 then now.margin else 0, if top + height >= snd now.extent then now.margin else 0)
        within = \case
            Line{place} -> seen place
            Fill place _ -> seen place
            Shadow _ _ -> True
            Slot place -> seen place
            Glass places -> any seen places
            Trace places -> any seen places
            Floating place _ -> seen place
        seen place = place.top + place.height > sight.scrolled - over && place.top < sight.scrolled + height + under
        outside = [moved 0 start item | max over under > 0, (start, pieces) <- nextTo (max over under) area sight, (_, item) <- itemsOf pieces]
        -- it goes from one side of the window to the other, and is the fainter the less there is under it, up to a line
        edge = (\level -> Shadow (Rectangle (-now.size / 2) (level - top + sight.scrolled) (width + 2 * overhang + now.size) 0) (sum [hiddenIn (lineOf now) under' sight' / lineOf now | (under', sight') <- now.areas, under'.path /= area.path, under'.path `isPrefixOf` area.path])) <$> area.edge
        -- a text that is higher than its sheet is scrolled in its dent
        held item = if isJust area.edge then inFrame item else item
        inFrame = \case
            Slot place -> Slot (cutOff place)
            Glass places -> Glass (map cutOff places)
            item -> item
        cutOff place = let from = max sight.scrolled place.top in place{top = from, height = min (sight.scrolled + height) (place.top + place.height) - from}
        scrolledAway = Pane{frame = Frame{name = "", place = Rectangle (left - overhang) (-now.overlaid) (width + 2 * overhang) now.overlaid, scrolled = 0}, items = Map.fromList (zip [0 ..] ([moved overhang (now.overlaid - sight.scrolled) item | (number', item@(Fill place _)) <- drawn, number' < 0, place.top < sight.scrolled] <> [moved overhang (now.overlaid + above) item | (above, pieces) <- partly <> gone, (_, item@Line{place}) <- itemsOf pieces, above + place.top < 0]))}
          where
            partly = [(unit.top - sight.scrolled, unit.pieces) | unit <- take 1 sight.placed]
            gone = concat [upwards above (fst (split area.path area.flow unit.path)) | unit <- take 1 sight.placed, let above = unit.top - sight.scrolled]
            upwards from = \case
                (_, pieces) : more | from > -now.overlaid -> let above = from - heightOf pieces in (above, pieces) : upwards above more
                _ -> []
