-- | A page in a window with a cursor in it. The cursor is on a thing, or it is a selection in the text, which goes from one place in what is read to another, over as many texts as are between. The keys are those of "Hekhal.Internal.Vim". Each area of the window keeps where the cursor was in it, and what floats over the others has the cursor for as long as it is there.
--
-- What is typed, and what keys do to things, are changes of the page's state. They are seen here at once, and whoever has the state makes them there ('made').
module Hekhal.Internal.Reading (
    Reading,
    Whole (..),
    wholeOf,
    nothing,
    reading,
    extentWithin,
    showing,
    sized,
    coveredBy,
    cursorOf,
    withCursor,
    entriesInSight,
    isEmpty,
    hungOn,
    hungAround,
    forkColumn,
    roads,
    footNamed,
    footed,
    steppedOver,
    aside,
    besideFrom,
    drawnBeyond,
    scrolledBy,
    scrolledAlone,
    clicked,
    draggedTo,
    press,
    typeIn,
    filled,
    made,
    timesChanged,
    enterText,
    typing,
    typedBefore,
    typedIn,
    placeAt,
    caretPlace,
    near,
    onPart,
    onNamed,
    editedText,
    around,
    acted,
    isSomewhere,
    Answer (..),
    typed,
    scene,
    unitsIn,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isSpace)
import Data.Foldable (fold, toList)
import Data.Function (on)
import Data.List (find, groupBy, isPrefixOf, mapAccumL, nub, sort, sortOn, uncons)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Typeable (Typeable)
import Dub.Key (Key (..), Modifier (..))
import Dub.Markdown (Markdown (..), blocks)
import Hekhal.Internal.Body (Body (..), Language (Hidden), Some (..), Way (Under), Widget (actions), isAround)
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Edit
import Hekhal.Internal.Heard (Unit (..))
import Hekhal.Internal.Lanes (Column, Lanes)
import Hekhal.Internal.Lanes qualified as Lanes
import Hekhal.Internal.Layout.Document (Block (..))
import Hekhal.Internal.Layout.Gutter (Link (..), hairlines, linksOf)
import Hekhal.Internal.Layout.Lines
import Hekhal.Internal.Layout.Node
import Hekhal.Internal.Layout.Space (Placed (..), Sight (..), Space (..), areaAt, areaOf, inSight, itemsIn, paned, revealed, scrolledToEnd, sheetsOf)
import Hekhal.Internal.Layout.Space qualified as Space
import Hekhal.Internal.Motion (Edge (..), Find (..), Motion (..), Pos (..), edgeOfMove, fromIndex, toIndex)
import Hekhal.Internal.Native (Phase (..))
import Hekhal.Internal.Place (Change, Place, given, pathOf, unkept, ($=))
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Select (EndMove (..), Selection (..), characterAt, endMove, lineBounds, wordStops)
import Hekhal.Internal.Shape (Fonts)
import Hekhal.Internal.Steps (Cursor (..), Spot (..))
import Hekhal.Internal.Vim
import Hekhal.Scene (Caret (..), Frame (..), Ink (..), Item (..), Lead (..), Pane (..), Rectangle (..), Scene (..))
import Hekhal.Scene qualified as Scene

-- | What a state shows, and what it would show after a change.
data Whole = Whole {body :: Body, changedBy :: Change -> Whole}

wholeOf :: (Typeable state, Widget (Place state)) => state -> Whole
wholeOf state = Whole{body = Body.body (Place.place state), changedBy = \change -> wholeOf (Place.changed change state)}

data Reading = Reading
    { whole :: Whole
    , made :: Change
    -- ^ By the last key or text.
    , space :: Space
    , focuses :: [Focus]
    -- ^ Where the cursor is, and where it last was in each other text and among the values in each other one, the latest first.
    , grasped :: Maybe Focus
    -- ^ The character that the mouse's button went down on.
    , typing :: Bool
    -- ^ Whether keys are text. What is selected then is what has been typed.
    , register :: Register
    , extending :: Bool
    , leading :: Edge
    -- ^ The end of a selection over several texts that motions move.
    , holding :: Hold
    , wanted :: Maybe (Double, Double)
    -- ^ The column that the cursor stays in as it goes up and down, until it goes across: a place in it, and its end.
    , wantedSize :: Maybe Size
    -- ^ What motions went from, where they came to something larger or smaller for want of it.
    , pending :: Pending
    , lastFind :: Maybe (Find, Char, Bool)
    , lastCommand :: Maybe Command
    }

-- | On the values from one to another, the second being the one the cursor is on, or on the text between two places, the first of which is read first.
data Focus = On Path Path | In Gap Gap
    deriving (Eq)

-- | A value with so many around it, or a character.
data Size = Deep Int | Letter

-- | A place between two characters of a block of text.
data Gap = Gap {block :: Path, index :: Int}
    deriving (Eq)

-- | Whether the key that extends the selection is held, and whether another was pressed meanwhile, after which letting go of it ends the extending.
data Hold = NotHeld | Holding | HoldUsed
    deriving (Eq)

-- | What a key asks of the app.
data Answer
    = -- | Nothing: it was for the cursor or for a thing.
      Taken
    | Copied Text
    | Followed Text
    | -- | It means nothing here.
      Unused
    deriving (Eq, Show)

data Direction = West | East | North | South
    deriving (Eq)

reading :: Fonts -> Double -> Reading
reading fonts size = Reading{whole = nothing, made = mempty, space = Space.space fonts size, focuses = [], grasped = Nothing, typing = False, register = Register "" False, extending = False, leading = RightEdge, holding = NotHeld, wanted = Nothing, wantedSize = Nothing, pending = noPending, lastFind = Nothing, lastCommand = Nothing}

nothing :: Whole
nothing = Whole{body = Many (Under Nothing) [], changedBy = const nothing}

-- | How often what it shows has changed, by its page or by its reader.
timesChanged :: Reading -> Int
timesChanged now = now.space.changes

showing :: Whole -> Reading -> Reading
showing whole before = after (Space.showing whole.body) before{whole, made = mempty}

-- | The entries of logs that begin in sight, by their names, and how far down.
entriesInSight :: Reading -> [(Text, Double)]
entriesInSight now =
    [ (called, unit.top - sight.scrolled)
    | (area, sight) <- now.space.areas
    , isJust area.entries
    , unit <- sight.placed
    , (depth, Thing (Some value) _) <- zip [0 ..] (bodiesOn now.space.root unit.path now.whole.body)
    , Just called <- [Body.name value]
    , ((first, _) : _) <- [unitsOf area.path area.flow (take depth unit.path)]
    , first == unit.path
    ]

-- | Whether there is a log that has no entries yet.
isEmpty :: Reading -> Bool
isEmpty now = or [null entries | (Area{entries = Just entries}, _) <- now.space.areas]

-- | With the lowest of these entries that is in a log here so far down there, if one is, and the cursor on that if it would be out of sight.
hungOn :: [(Text, Double)] -> Reading -> Reading
hungOn those now = fromMaybe now (listToMaybe [hanging | (called, top) <- reverse those, Just path <- [pathNamed called now.space.root], Just (area, _) <- [areaOf path now.space], isJust area.entries, ((unit, _) : _) <- [unitsOf area.path area.flow path], let hanging = with path (Space.hung unit top)])
  where
    with path hang
        | now.typing = after hang now
        | isSeen there = there
        | otherwise = maybe there (\moved' -> having (hang moved'.space) moved') (onThing path now)
      where
        there = having (hang now.space) now

-- | The same, unless the cursor would be out of sight.
hungAround :: [(Text, Double)] -> Reading -> Reading
hungAround those now = let there = hungOn those now in if there.focuses == now.focuses then there else now

-- | The column of the page's log, if that forks.
forkColumn :: Reading -> Maybe Column
forkColumn now = listToMaybe [column' | (Area{column = Just column'}, _) <- now.space.areas]

-- | The ways to the lanes on both sides from where the cursor is: on each side to those that part from this one the least far above that, the nearest lane first.
roads :: Reading -> Lanes
roads now = fromMaybe mempty do
    (focus, sheet, _) <- focusOf now
    -- the short sheet is after every entry
    let area = NonEmpty.last (sheetsOf sheet now.space)
    (entries, column') <- (,) <$> area.entries <*> area.column
    let here = length (takeWhile (\entry -> readingOrder area.path area.flow entry.path (at focus) /= GT) entries) - 1
        places = Map.fromList (zip (map (.name) entries) [0 ..])
        -- what isn't here is above all that is
        nearest ways = let above = [(place, way) | way <- ways, let place = Map.findWithDefault (-1) way.from places, place <= here] in [way | (place, way) <- above, place == maximum (map fst above)]
    Just (Lanes.Lanes column'.lanes.here (nearest column'.lanes.left) (nearest column'.lanes.right))

-- | How far down the window the foot of a log's entry is, in sight or not.
footNamed :: Text -> Reading -> Maybe Double
footNamed called now = listToMaybe [area.place.top + foot | Just path <- [pathNamed called now.space.root], Just (area, sight) <- [areaOf path now.space], isJust area.entries, Just foot <- [Space.footOf area sight path]]

-- | With it there, if there is one.
footed :: Text -> Double -> Reading -> Reading
footed called down now = fromMaybe now do
    path <- pathNamed called now.space.root
    (area, _) <- areaOf path now.space
    Just now{space = Space.footed path (down - area.place.top) now.space}

-- | Come from another lane, which has the same as this one down to the entry of a name. That is where it was there, and so is the cursor if it was on what both have. If not, it is on what is as far down here, or the nearest to that.
steppedOver :: Text -> Reading -> Reading -> Reading
steppedOver called before now = fromMaybe there do
    (focus, area, sight) <- focusOf before
    path <- pathNamed called before.space.root
    if isNothing area.edge && readingOrder area.path area.flow (at focus) path == GT && not (path `isPrefixOf` at focus)
        then do
            line <- lineOn focus area
            level <- (\foot -> foot - sum [heightOf pieces | (_, pieces) <- unitsOf area.path area.flow line.unit] + line.place.top) <$> Space.footOf area sight line.unit
            path' <- pathNamed called there.space.root
            (area', sight') <- areaOf path' there.space
            let isAfter unit = not (path' `isPrefixOf` unit) && readingOrder area'.path area'.flow unit path' == GT
                after' = concatMap linesOf (dropWhile (not . isAfter . fst) (snd (split area'.path area'.flow path')))
                nearest = sortOn fst [(abs (unit.top - sight'.scrolled + one.place.top - level), one) | unit <- sight'.placed, isAfter unit.path, one <- linesOf (unit.path, unit.pieces)]
            -- where none is there, all are above the window, or all are below
            landing <- listToMaybe (map snd nearest <> (if any (> level) (Space.footOf area' sight' path') then id else reverse) after')
            let size = sizeOf area focus before
                wanted = fromMaybe (columnAt focus area before) before.wanted
            Just (arriving [landing] (ofSize there.space area' size (fst wanted) landing) there){wantedSize = Just size, wanted = Just wanted, typing = False, extending = False}
        else (\cursor -> withCursor cursor{scrolls = [], isTyping = False} there) =<< cursorOf before
  where
    there = maybe now (\foot -> footed called foot now) (footNamed called before)
    lineOn focus area = case focus of
        In _ gap -> lineWith area gap
        On _ path -> listToMaybe (linesBelow area path)

-- | Seen beside another page, and not read.
aside :: Reading -> Reading
aside now = now{space = now.space{hasSheets = False}}

-- | What a page has beside another, further down the window than the foot of what both have: its log from there on.
besideFrom :: Double -> Reading -> [(Int, Pane)]
besideFrom foot now = [(1, below pane) | (number, (Area{column = Just _}, _)) <- paned now.space, pane <- toList (Map.lookup number (scene now).panes)]
  where
    -- neither the cursor nor the marks of its roads
    below Pane{frame = Frame{name, place, scrolled}, items} =
        let by = max 0 (foot - place.top)
            Rectangle left top width height = place
            frame = Frame{name, place = Rectangle left (top + by) width (max 0 (height - by)), scrolled = scrolled + by}
         in Pane{frame, items = Map.filterWithKey (\number item -> (number >= 0 || number <= -1000) && Scene.footIn Pane{frame, items} item > foot + 0.5) items}

-- | Where the cursor is and how far things are scrolled, as plain data.
cursorOf :: Reading -> Maybe Cursor
cursorOf now = cursor <$> listToMaybe now.focuses
  where
    cursor = \case
        On one other -> from (Spot (spelled now.space.root one) Nothing) (Spot (spelled now.space.root other) Nothing)
        In one other -> from (spot one) (spot other)
    spot gap = Spot (spelled now.space.root gap.block) (Just gap.index)
    from one other = Cursor{from = one, to = other, isTyping = now.typing, isExtending = now.extending, scrolls = [(spelled now.space.root unit, top) | (unit, top) <- Space.scrolls now.space]}

-- | With the cursor there and all scrolled as it was then, if what it was on is here.
withCursor :: Cursor -> Reading -> Maybe Reading
withCursor cursor now = do
    focus <- case (cursor.from, cursor.to) of
        (Spot one (Just start), Spot other (Just end)) -> In <$> gapAt one start <*> gapAt other end
        (Spot one _, Spot other _) -> On <$> pathAt one <*> pathAt other
    let there = foldl' (\space (unit, top) -> maybe space (\path -> Space.scrolledTo path top space) (pathSpelled now.space.root unit)) now.space cursor.scrolls
        typing = cursor.isTyping && isJust (editedAt now.space.root (at focus))
    pure (inSightAgain (focusing focus now{space = there, typing, extending = cursor.isExtending, wanted = Nothing}))
  where
    pathAt hops = pathSpelled now.space.root hops >>= \path -> path <$ guard (any (not . null . (`linesBelow` path) . fst) (areaOf path now.space))
    gapAt hops index = do
        block <- pathSpelled now.space.root hops
        (area, _) <- areaOf block now.space
        inBlock area Gap{block, index}

-- | How wide and high it is where it has no more than so much.
extentWithin :: Double -> Double -> Reading -> (Double, Double)
extentWithin width height now = Space.extentWithin width height now.space

-- | What is typed stays in sight of a window that gets lower, as it does over a phone's keyboard.
sized :: Double -> Double -> Reading -> Reading
sized width height now
    | (width, height) == now.space.extent = now
    | otherwise = after (seen . Space.sized width height) now
  where
    seen space
        | now.typing, In _ end : _ <- now.focuses, Just (area, _) <- areaOf end.block space, Just line <- lineWith area end = revealed line space
        | otherwise = space

-- | What is scrolled out of the window is still seen for so much above it.
coveredBy :: Double -> Reading -> Reading
coveredBy overlaid now = now{space = now.space{overlaid}}

-- | What is out of sight is drawn for so much above and below.
drawnBeyond :: Double -> Reading -> Reading
drawnBeyond margin now = now{space = now.space{margin}}

-- | Scrolls what is at a place in the window, down if positive, and pushes the cursor along.
scrolledBy :: Double -> Double -> Double -> Reading -> Reading
scrolledBy left top by = pushed . scrolledAlone left top by

-- | The same with the cursor where it was, in sight or not. Over a short sheet that all is in sight of, it is the log that is scrolled.
scrolledAlone :: Double -> Double -> Double -> Reading -> Reading
scrolledAlone left top by now = now{space = maybe id (\(area, _) -> Space.scrolledBy (if fits area then NonEmpty.last (sheetsOf area now.space) else area).path by) (areaAt left top now.space) now.space}
  where
    fits area = isJust area.edge && sum (map (heightOf . snd) (unitsOf area.path area.flow area.path)) <= area.place.height + 0.5

-- | What is typed of a command.
typed :: Reading -> Text
typed now = (if now.extending then "d" else "") <> showPending now.pending

-- * Where the cursor is

-- | What the cursor is on, unless there is nothing to be on.
focusOf :: Reading -> Maybe (Focus, Area, Sight)
focusOf now = case now.focuses of
    focus : _ | Just (area, sight) <- areaOf (at focus) now.space -> Just (focus, area, sight)
    _ -> Nothing

isSomewhere :: Reading -> Bool
isSomewhere = isJust . focusOf

at :: Focus -> Path
at = \case
    On _ path -> path
    In _ gap -> gap.block

-- | The lines of what is at a path in an area, from the first or from the last.
linesBelow, linesAbove :: Area -> Path -> [TextLine]
linesBelow area path = [line | unit <- unitsOf area.path area.flow path, line <- linesOf unit, path `isPrefixOf` line.block]
linesAbove area path = [line | unit <- unitsOfBackwards area.path area.flow path, line <- reverse (linesOf unit), path `isPrefixOf` line.block]

-- | The line of a block that has a character.
lineWith :: Area -> Gap -> Maybe TextLine
lineWith area gap = listToMaybe (reverse (takeWhile ((<= gap.index) . (.from)) (linesBelow area gap.block)))

-- | The gap, or the end of its block's text where that is shorter now, as a cut one is in a narrower window.
inBlock :: Area -> Gap -> Maybe Gap
inBlock area gap = case linesBelow area gap.block of
    [] -> Nothing
    lines' -> Just gap{index = min gap.index (Text.length (textOf lines'))}

-- | The text that a block is a paragraph of.
textAround :: Path -> Path
textAround block = take (length block - 1) block

startOf, endOf :: Area -> Path -> Maybe Gap
startOf area path = (\line -> Gap line.block line.from) <$> listToMaybe (linesBelow area path)
endOf area path = (\line -> Gap line.block (line.from + Text.length line.text - 1)) <$> listToMaybe (linesAbove area path)

compared :: Area -> Gap -> Gap -> Ordering
compared area one other = readingOrder area.path area.flow one.block other.block <> compare one.index other.index

overTexts :: Focus -> Bool
overTexts = \case
    In one other -> textAround one.block /= textAround other.block
    On _ _ -> False

-- | Of a selection over several texts, the part in the one that its moving end is in.
narrowed :: Area -> Edge -> Focus -> Focus
narrowed area leading focus = case focus of
    In one other | overTexts focus -> case leading of
        RightEdge -> maybe focus (`In` other) (startOf area (textAround other.block))
        LeftEdge -> maybe focus (In one) (endOf area (textAround one.block))
    _ -> focus

-- | The thing among words that has the character after a gap, and which characters are its own.
thingAt :: Gap -> Space -> Maybe ((Int, Int), Path)
thingAt gap now = thingIn now.fonts now.size now.root gap.block gap.index

-- | The values around a block that the cursor can be on, the outermost first: those in its area, and the text itself if a value doesn't show it alone.
valuesAround :: Space -> Area -> Path -> [Path]
valuesAround now area path = values <> [text | null values || last values <> [0] /= text]
  where
    text = textAround path
    values = [value | count <- [length area.path .. length text], let value = take count text, isThing now.root value]

-- | With the cursor on the character nearest to a place in the window. In the text that is being typed it goes between two.
clicked :: Double -> Double -> Reading -> Reading
clicked left top now = fromMaybe now do
    (area, sight) <- areaAt left top now.space
    line <- lineNear left top area sight
    let across = left - area.place.left
        there = gapNear now.space across line
        typed' = (,) <$> (editedAt now.space.root . at . (\(focus, _, _) -> focus) =<< focusOf now) <*> editedAt now.space.root line.block
        character = onCharacter now.space across line
    Just case typed' of
        Just ((here, _), (value, _)) | now.typing, here == value -> focusing (In there there) now{grasped = Nothing, wanted = Nothing}
        _ -> focusing character now{grasped = Just character, typing = False, extending = False, pending = noPending, wanted = Nothing}

-- | With all selected from the character that was clicked to the one nearest to a place.
draggedTo :: Double -> Double -> Reading -> Reading
draggedTo left top now = fromMaybe now do
    In one other <- now.grasped
    (area, sight) <- areaOf one.block now.space
    line <- lineNear left top area sight
    In from to <- Just (onCharacter now.space (left - area.place.left) line)
    Just if compared area from one == LT then focusing (In from other) now{leading = LeftEdge} else focusing (In one to) now{leading = RightEdge}

-- | The line that is wholly in sight and nearest to a place in the window.
lineNear :: Double -> Double -> Area -> Sight -> Maybe TextLine
lineNear left top area sight = snd <$> listToMaybe (sortOn far (inSight area sight))
  where
    far (from, line) = (outside (top - area.place.top) from line.place.height, outside (left - area.place.left) line.place.left line.place.width)
    outside place start size = max 0 (max (start - place) (place - start - size))

-- | How many values are around one.
depthOf :: Space -> Area -> Path -> Int
depthOf now area path = length [() | count <- [length area.path .. length path - 1], isThing now.root (take count path)]

-- | On the value around a line that is as deep as asked, or on the deepest.
onValue :: Space -> Area -> Int -> TextLine -> Focus
onValue now area depth line = On value value
  where
    values = valuesAround now area line.block
    value = values !! min depth (length values - 1)

-- | On the character of a line that is so far across the area, or in the line if it is empty.
onCharacter :: Space -> Double -> TextLine -> Focus
onCharacter now across line = case characterUnder now.fonts across line of
    Just index -> In (Gap line.block index) (Gap line.block (index + 1))
    Nothing -> In (Gap line.block line.from) (Gap line.block line.from)

-- | The place between two characters of a line that is nearest to so far across the area.
gapNear :: Space -> Double -> TextLine -> Gap
gapNear now across line = Gap line.block (line.from + length (takeWhile (\(from, to) -> (from + to) / 2 <= across) (characters now.fonts line)))

-- | The size that the cursor goes on with.
sizeOf :: Area -> Focus -> Reading -> Size
sizeOf area focus now = fromMaybe (case focus of On path _ -> Deep (depthOf now.space area path); In _ _ -> Letter) now.wantedSize

ofSize :: Space -> Area -> Size -> Double -> TextLine -> Focus
ofSize now area size across line = case size of
    Deep depth -> onValue now area depth line
    Letter -> onCharacter now across line

-- | On what is of a size at a line that a focus goes to, or, if the line isn't in the column, on all that the focus isn't in.
comingTo :: Space -> Area -> Size -> (Double, Double) -> Focus -> TextLine -> Focus
comingTo now area size column@(across, _) focus line
    | inColumn column line = ofSize now area size across line
    | otherwise = maybe (onValue now area 0 line) (\value -> On value value) (find (not . (`isPrefixOf` at focus)) (valuesAround now area line.block))

inColumn :: (Double, Double) -> TextLine -> Bool
inColumn (_, end) line = fst line.column < end

-- | Whether a path is that of one of the values from one to another, or is in one of them.
among :: Area -> Path -> Path -> Path -> Bool
among area one other path = one `isPrefixOf` path || other `isPrefixOf` path || order one path /= order other path
  where
    order = readingOrder area.path area.flow

-- | Which characters of a line are between two places, if any are, or if both are the same one in it.
selectedIn :: Area -> Gap -> Gap -> TextLine -> Maybe (Int, Int)
selectedIn area one other line
    | one == other = if one.block == line.block && start >= 0 && start < size then Just (start, start) else Nothing
    | from < to = Just (from, to)
    | otherwise = Nothing
  where
    size = Text.length line.text
    start = place one
    (from, to) = (max 0 start, min size (place other))
    place gap
        | gap.block == line.block = gap.index - line.from
        | readingOrder area.path area.flow gap.block line.block == LT = 0
        | otherwise = size

covers :: Area -> Focus -> TextLine -> Bool
covers area focus line = case focus of
    On one other -> among area one other line.block
    In one other -> isJust (selectedIn area one other line)

-- * What changes around the cursor

-- | The cursor once the page shows something else, or has another size: where it was, or where what it was on has been replaced. The scroll keeps it in sight, but at the end of a log, or with the cursor at the very end, what comes pushes it along.
after :: (Space -> Space) -> Reading -> Reading
after change before = if follows then pushed now else steadied before now
  where
    now = having (change before.space) before
    follows = not now.typing && maybe True (\(focus, area, sight) -> Space.isAtEnd sight && (isJust area.entries || any (covers area focus) (take 1 (linesAbove area area.path)))) (focusOf before)

-- | The cursor in what the space has become, in sight or not.
having :: Space -> Reading -> Reading
having now before = before{space = now, focuses, grasped = relocated before.space now =<< before.grasped, typing = before.typing && any (isJust . editedAt now.root . at) (take 1 focuses)}
  where
    focuses = case ([focus | Just focus <- map (relocated before.space now) before.focuses], before.focuses) of
        (focus : others, was : _) | before.typing -> fromMaybe focus (typedOn focus was) : others
        (others, _) -> others
    -- in a text that something else has changed, the cursor stays in front of what was after it
    typedOn focus was = do
        In one other <- Just was
        (_, old) <- editedAt before.space.root other.block
        (path, new) <- editedAt now.root (at focus)
        let behind = Text.drop (indexIn old other) old
            alike = maybe 0 (\(same, _, _) -> Text.length same) (Text.commonPrefixes old new)
            end = Text.length new - Text.length behind
        guard (old /= new && behind `Text.isSuffixOf` new)
        Just (In (gapIn path new (min end (min alike (indexIn old one)))) (gapIn path new end))

isSeen :: Reading -> Bool
isSeen now = maybe False (\(focus, area, sight) -> any (covers area focus . snd) (inSight area sight)) (focusOf now)

-- | Scrolled to where all that the cursor is on is in sight if it was before, or some of it if some was.
steadied :: Reading -> Reading -> Reading
steadied before now = case focusOf now of
    Nothing -> pushed now
    Just (focus, area, _)
        | wasWhole || isSeen before && not (isSeen now) -> arriving (reach focus area now) focus now
        | otherwise -> now
  where
    wasWhole = case focusOf before of
        Nothing -> True
        Just (focus, area, sight) -> let seen = [(line.unit, line.number) | (_, line) <- inSight area sight] in all (\line -> (line.unit, line.number) `elem` seen) (reach focus area before)

-- | With what the cursor is on in sight, if none of it was.
inSightAgain :: Reading -> Reading
inSightAgain now = case focusOf now of
    Just (focus, area, _) | not (isSeen now) -> arriving (reach focus area now) focus now
    _ -> now

-- | What is to be in sight of what the cursor is on: as much of a value as there is room for from its start, and the ends of a selection, the one that moves last.
reach :: Focus -> Area -> Reading -> [TextLine]
reach focus area now = case focus of
    On _ path -> reverse (take (rowsIn now.space area) (linesBelow area path))
    In one other -> [line | gap <- if now.leading == LeftEdge && not now.typing then [lastOf one other, one] else [one, if now.typing then other else lastOf one other], Just line <- [lineWith area gap]]
  where
    lastOf one other = if one == other then other else other{index = max 0 (other.index - 1)}

-- | How many lines of prose an area has room for.
rowsIn :: Space -> Area -> Int
rowsIn now area = max 1 (floor (area.place.height / Space.lineOf now))

-- | With the cursor pushed along by what scrolled it out of sight, in its column, unless a selection is being extended or text typed. Where there was no cursor it is on the first value in sight, or in a log on the last.
pushed :: Reading -> Reading
pushed now = case focusOf now of
    Nothing -> case [(area, line) | (area, sight) <- now.space.areas, line <- take 1 ((if isJust area.entries then reverse else id) (map snd (inSight area sight)))] of
        (area, line) : _ -> focusing (onValue now.space area 0 line) now
        [] -> now
    Just (focus, area, sight)
        | not now.extending
        , not now.typing
        , seen@(first : _) <- map snd (inSight area sight)
        , not (isSeen now) ->
            let isAbove = readingOrder area.path area.flow (at focus) first.block == LT
                far = case focus of
                    In one other -> columnOf now.space area (if isAbove then RightEdge else LeftEdge) one other
                    On _ _ -> Nothing
                (across, end) = columnAt focus area now
                column = fromMaybe (fromMaybe across far, end) now.wanted
                size = sizeOf area focus now
                units' = groupBy ((==) `on` (.unit)) seen
                line = fromMaybe first (if isAbove then firstIn South column units' else firstIn North column (reverse units'))
             in (focusing (comingTo now.space area size column focus line) now){wanted = Just column, wantedSize = Just size}
        | otherwise -> now

-- | How far across its area the character at an end of a selection is, or the end of the line that it is after. To the right end of nothing, at the start of a line, belongs what is before the line.
columnOf :: Space -> Area -> Edge -> Gap -> Gap -> Maybe Double
columnOf now area edge one other = across <$> lineWith area gap
  where
    gap = endingAt edge one other
    across line = case drop (gap.index - line.from) (characters now.fonts line) of
        _ | edge == RightEdge, other.index == 0 -> beforeLine
        (left, _) : _ -> left
        [] -> right line

beforeLine :: Double
beforeLine = -1e9

-- | The character at an end of a selection.
endingAt :: Edge -> Gap -> Gap -> Gap
endingAt edge one other = if edge == LeftEdge then one else other{index = max 0 (other.index - 1)}

-- | The cursor elsewhere, which for each text, and for the values in each other one, is remembered. A thing among words is taken whole, as if it were a letter.
focusing :: Focus -> Reading -> Reading
focusing to now = now{focuses = focus : filter ((/= spot focus) . spot) now.focuses, wantedSize = if take 1 now.focuses == [focus] then now.wantedSize else Nothing}
  where
    focus = case to of
        In one other -> let (from, end) = (edgeIn fst one, edgeIn snd other) in if one == other && from == one then to else In from end
        On _ _ -> to
    -- at the edge of a thing it is outside of it
    edgeIn side gap = case thingAt gap now.space of
        Just (range, _) | gap.index /= fst range -> gap{index = side range}
        _ -> gap
    spot = \case
        In _ gap -> (True, textAround gap.block)
        On _ path -> (False, maybe path (\(area, _) -> last (area.path : [value | count <- [length area.path .. length path - 1], let value = take count path, isThing now.space.root value])) (areaOf path now.space))

-- | A focus once the space has changed. If what it was on is gone, it is on what is in its place, unless its whole area is gone. Of a selection with one end gone, what is left is the part around the other.
relocated :: Space -> Space -> Focus -> Maybe Focus
relocated before now = \case
    On one other
        | kept other -> Just (On (if kept one then one else other) other)
        | otherwise -> do
            (was, _) <- areaOf other before
            (area, line) <- replacing other
            Just (onValue now area (depthOf before was other) line)
    In one other -> case (inText one, inText other) of
        (Just a, Just b) -> Just (In a b)
        (Just a, Nothing) -> In a <$> endIn endOf a
        (Nothing, Just b) -> (`In` b) <$> endIn startOf b
        _ -> onCharacter now 0 . snd <$> replacing other.block
  where
    replacing path = find (\(area, _) -> Just area.path == ((.path) . fst <$> areaOf path before)) (firstOf (instead path))
    firstOf path = areaOf path now >>= \(area, _) -> (area,) <$> listToMaybe (linesBelow area path)
    kept path = instead path == path && isJust (firstOf path)
    endIn end gap = areaOf gap.block now >>= \(area, _) -> end area (textAround gap.block)
    inText gap = ((\(area, _) -> inBlock area gap) =<< areaOf gap.block now) <|> endIn endOf gap
    -- the path, up to a child that is where the one that is gone was
    instead = go []
      where
        go known = \case
            number : rest
                | number `elem` numbers -> go (known <> [number]) rest
                | not (null numbers) -> known <> [numbers !! min (length numbers - 1) (length (takeWhile (/= number) (numbersAt before.root known)))]
              where
                numbers = numbersAt now.root known
            _ -> known

-- * Going from line to line

-- | The next line of an area that way, up and down in a column or, in a unit that has nothing there, out of it. An empty line, which has no width, isn't beyond itself.
beyond :: Direction -> (Double, Double) -> Area -> TextLine -> Maybe TextLine
beyond direction column area line = case direction of
    South -> firstIn South column (filter (\other -> inColumn column other && other.place.top >= bottom line - 0.5) beside : map linesOf later)
    North -> firstIn North column (filter (\other -> inColumn column other && bottom other <= line.place.top + 0.5) beside : map linesOf before)
    East -> listToMaybe (sortOn (.place.left) [other | other <- level, other.place.left > line.place.left])
    West -> listToMaybe (sortOn (negate . (.place.left)) [other | other <- level, other.place.left < line.place.left])
  where
    (before, here) = split area.path area.flow line.unit
    (beside, later) = (concatMap linesOf (take 1 here), drop 1 here)
    level = [other | other <- beside, other.place.top < bottom line - 0.5, bottom other > line.place.top + 0.5]

-- | Of units that come one after another that way, the first line of a column, or the first one if nothing of the unit is in it. Of a unit that ends to the left of it, it is the line furthest to the right.
firstIn :: Direction -> (Double, Double) -> [[TextLine]] -> Maybe TextLine
firstIn direction column@(across, _) units' = do
    unit <- find (not . null) units'
    let found = case filter (inColumn column) unit of
            [] -> unit
            inside -> inside
        isFirst other
            | direction == South = other.place.top < minimum (map bottom found) - 0.5
            | otherwise = bottom other > maximum (map (.place.top) found) + 0.5
    (leftmost, others) <- uncons (sortOn (.place.left) (filter isFirst found))
    -- a line's first letter may hang out of it a little
    Just (last (leftmost : takeWhile (\other -> other.place.left <= across + other.place.height / 4) others))

-- | A place in the column that what the cursor is on is in, and where that ends.
columnAt :: Focus -> Area -> Reading -> (Double, Double)
columnAt focus area now = case focus of
    In _ gap -> maybe (0, 1 / 0) (\line -> (line.place.left, snd line.column)) (lineWith area gap)
    On _ path -> case take (rowsIn now.space area) (linesBelow area path) of
        [] -> (0, 1 / 0)
        lines'@(first : _) -> (first.place.left, maximum (map (snd . (.column)) lines'))

-- | Where the cursor comes to in the area next to its own: where it was there, if that is in sight, or at the line nearest to where it comes from.
intoNext :: Direction -> Focus -> Area -> Sight -> Double -> TextLine -> Reading -> Maybe Focus
intoNext direction focus area sight far line now = listToMaybe (sortOn (distance . (.place) . fst) (filter (isBeyond . (.place) . fst) [other | other@(there, seen) <- now.space.areas, not (null (inSight there seen))])) >>= entered
  where
    from = area.place
    isBeyond to = case direction of
        West -> to.left + to.width <= from.left + 0.5
        East -> to.left >= from.left + from.width - 0.5
        North -> to.top + to.height <= from.top + 0.5
        South -> to.top >= from.top + from.height - 0.5
    middle = from.top + maybe 0 (\unit -> unit.top - sight.scrolled) (find ((== line.unit) . (.path)) sight.placed) + line.place.top + line.place.height / 2
    outside place low size = max 0 (max (low - place) (place - low - size))
    distance to = case direction of
        West -> (outside middle to.top to.height, from.left - to.left - to.width)
        East -> (outside middle to.top to.height, to.left - from.left)
        North -> (outside (from.left + far) to.left to.width, from.top - to.top - to.height)
        South -> (outside (from.left + far) to.left to.width, to.top - from.top)
    entered (there, seen) = remembered (inSight there seen)
      where
        -- between a log and its short sheet it goes from line to line
        isOneWith = any ((== there.path) . (.path)) (sheetsOf area now.space)
        remembered lines' = case find ((== Just there.path) . fmap ((.path) . fst) . (`areaOf` now.space) . at) now.focuses of
            Just other | not isOneWith, any (covers there other . snd) lines' -> Just other
            _ -> ofSize now.space there (sizeOf area focus now) place . snd <$> listToMaybe (sortOn (\(top, line') -> (nearness top, sideways line')) lines')
        nearness top = case direction of
            South -> top
            North -> -top
            _ -> abs (there.place.top + top - middle)
        sideways line' = if direction == West then -line'.place.left else outside place line'.place.left line'.place.width
        place = case direction of
            West -> there.place.width
            East -> 0
            _ -> from.left + far - there.place.left

-- * Keys

-- | A key pressed, held or let go, given what it does to things, the innermost of which is first.
press :: ([Map Text Change] -> Maybe Change) -> Phase -> Key -> [Modifier] -> Reading -> (Reading, Answer)
press act phase key modifiers before = case phase of
    _ | now.typing -> if phase == Release then (now, Taken) else whileTyping act key modifiers now
    Release
        | extends -> (if now.holding == HoldUsed then now{extending = False, holding = NotHeld, pending = noPending} else now{holding = NotHeld}, Taken)
        | otherwise -> (now, Unused)
    Repeat | extends && now.holding /= NotHeld -> (now, Taken)
    _ | Just (focus, area, _) <- focusOf now -> let (done, answer) = pressed act key modifiers focus area now in (done{holding = holdingIn done}, answer)
    _ -> maybe (now, Unused) (,Taken) (acted act now)
  where
    now = before{made = mempty}
    extends = key == KChar 'd' && null modifiers
    holdingIn done
        | not done.extending = NotHeld
        | extends && not now.extending = Holding
        | now.holding == Holding && not extends = HoldUsed
        | otherwise = now.holding

pressed :: ([Map Text Change] -> Maybe Change) -> Key -> [Modifier] -> Focus -> Area -> Reading -> (Reading, Answer)
pressed act key modifiers whole area before
    | Just scrolled <- scrolledByKey key modifiers area now = (pushed scrolled, Taken)
    | otherwise = brought case feed before.pending (synonym key) modifiers of
        Typing pending -> (before{pending}, Taken)
        Cancelled -> (now, Taken)
        Run (RepeatFind backward count opposite)
            | Just (sought, wanted, asked) <- now.lastFind -> repeatable (Move (Seek (if backward then Find (not sought.forward) sought.till else sought) wanted) count (asked /= opposite)) now.lastFind
            | otherwise -> (now, Taken)
        Run RepeatCommand -> maybe (now, Taken) perform now.lastCommand
        Run command@(OtherKey _ _) -> perform command
        Run command -> repeatable command case command of
            Move (Seek sought wanted) _ opposite -> Just (sought, wanted, opposite)
            _ -> now.lastFind
  where
    now = before{pending = noPending}
    brought (done, answer) = (if done.typing then done else inSightAgain done, answer)
    repeatable command lastFind = case perform command of
        (done, Unused) -> (done, Unused)
        (done, answer) -> (done{lastCommand = Just command, lastFind}, answer)
    -- of a selection over several texts, most commands are for the part where its moving end is
    perform command = if isForAll command then performed whole now command else let part = narrowed area now.leading whole in performed part (focusing part now) command
    isForAll = \case
        Move _ _ _ -> now.extending
        FirstWidget -> now.extending
        LastWidget -> now.extending
        ToggleSelect -> True
        Copy -> True
        CopyLines -> True
        Cut -> True
        CutLines -> True
        Substitute -> True
        SubstituteLines -> True
        _ -> False

    performed focus here = \case
        ToggleSelect
            | On _ other <- focus, not here.extending -> ((focusing (On other other) here){extending = True}, Taken)
            | otherwise -> (here{extending = not here.extending}, Taken)
        Copy -> copying' False here
        CopyLines -> copying' True here
        Cut -> maybe unused (copying' False) (cutting cut here)
        CutLines -> maybe unused (copying' True) (cutting cutLines here)
        PasteAfter -> changing (pasteAfter here.register)
        PasteBefore -> changing (pasteBefore here.register)
        JoinLines -> changing joinLines
        StartInsert insertion -> maybe unused inserting (edited (startInsert insertion) here)
        Substitute -> maybe unused (inserting . fst . copying' False) (cutting substitute here >>= edited (startInsert AtCursor))
        SubstituteLines -> maybe unused (inserting . fst . copying' True) (cutting substituteLines here >>= edited (startInsert AtCursor))
        ToAnswered -> (fromMaybe here (toAnswered focus here), Taken)
        FirstWidget -> (toEnd True focus area here, Taken)
        LastWidget -> (toEnd False focus area here, Taken)
        Collapse opposite | In one other <- focus -> (focusing (collapsed opposite one other) here, Taken)
        Move motion count opposite
            | In one other <- focus -> (moveIn motion count opposite one other area here, Taken)
            | On one other <- focus, Just direction <- directionOf motion -> let there = moveOn direction (fromMaybe 1 count) one other area here in if direction `elem` [West, East] && there.focuses == here.focuses then unused else (there, Taken)
        OtherKey (KChar 'j') [MCtrl] | Just outer <- outside -> ((focusing outer here){extending = False, wanted = here.wanted <|> Just (columnAt focus area here)}, Taken)
        OtherKey (KChar 'k') [MCtrl] | On _ path <- focus, Just (line, inner) <- inside path -> (arriving [line] inner here{extending = False, wanted = Nothing}, Taken)
        OtherKey KEsc []
            | here.extending -> (now{extending = False}, Taken)
            | focus /= whole -> (here, Taken)
            | On one other <- focus, one /= other -> (focusing (On other other) here, Taken)
        OtherKey KEnter []
            | Just url <- linkUnder focus area here -> (here, Followed url)
            | Just done <- acted act here -> (done, Taken)
            | In one other <- focus -> (moveIn DownLine Nothing False one other area here, Taken)
        _ -> unused
      where
        -- what is nothing to the cursor here is for the thing that it is on
        unused = maybe (here, Unused) (,Taken) (acted act here)
        -- what is copied is what was selected before the change
        copying' lines' done = let text = copying isWhole focus area here.space; isWhole = lines' && not (overTexts focus) && isText in (done{register = Register text isWhole}, Copied text)
        isText = case focus of
            In _ _ -> True
            On _ _ -> False
        changing change = maybe unused (,Taken) (edited change here)
        inserting done = (done{typing = True, extending = False}, Taken)
        outside = case focus of
            In _ gap -> onValue here.space area maxBound <$> lineWith area gap
            On _ path -> let depth = depthOf here.space area path in if depth == 0 then Nothing else onValue here.space area (depth - 1) <$> listToMaybe (linesBelow area path)
        -- to where the cursor last was in it
        inside path = remembered <|> ((\line -> (line, if isInnermost line then onCharacter here.space 0 line else onValue here.space area depth line)) <$> firstIn South (fromMaybe (0, 1 / 0) here.wanted) (groupBy ((==) `on` (.unit)) (linesBelow area path)))
          where
            depth = depthOf here.space area path + 1
            isInnermost line = depth >= length (valuesAround here.space area line.block)
            remembered = do
                past <- find (\other -> path `isPrefixOf` at other && path /= at other) (drop 1 here.focuses)
                line <- case past of
                    In gap _ -> lineWith area gap
                    On _ value -> listToMaybe (linesBelow area value)
                case past of
                    In _ _ | isInnermost line -> Just (line, past)
                    _ | isInnermost line -> Nothing
                    _ -> Just (line, onValue here.space area depth line)

-- * Typing

-- | With the cursor typing at the end of the first text there is to edit.
enterText :: Reading -> Reading
enterText now = case [(line, end) | (area, _) <- now.space.areas, line <- linesAbove area area.path, Just _ <- [editedAt now.space.root line.block], let end = Gap line.block (line.from + Text.length line.text - 1)] of
    (line, end) : _ -> (arriving [line] (In end end) now){typing = True, extending = False}
    [] -> now

-- | The text to edit that the cursor is in, as it is now.
editedText :: Reading -> Maybe Text
editedText now = focusOf now >>= \(focus, _, _) -> snd <$> editedAt now.space.root (at focus)

-- | While text is typed, what of it is before the cursor.
typedBefore :: Reading -> Maybe Text
typedBefore now = do
    guard now.typing
    (_, text, Selection _ end) <- selectedText now
    Just (Text.take end text)

-- | The text to edit that all of the selection is in, with its path.
selectedText :: Reading -> Maybe (Path, Text, Selection)
selectedText now = do
    (In one other, _, _) <- focusOf now
    (path, text) <- editedAt now.space.root one.block
    guard (path `isPrefixOf` other.block)
    Just (path, text, Selection (indexIn text one) (indexIn text other))

-- | The text that is typed in, as its place says, and the index of the cursor in it.
typedIn :: Reading -> Maybe ([Text], Int)
typedIn now = do
    guard now.typing
    (path, _, Selection _ end) <- selectedText now
    (\text -> (pathOf text, end)) <$> writingAt path now

-- | Where the caret would be at an index of the text that is typed in.
placeAt :: Int -> Reading -> Maybe Rectangle
placeAt index now = do
    (path, text, _) <- selectedText now
    let there = gapIn path text index
    caretPlace now{focuses = In there there : drop 1 now.focuses}

near :: Reading -> Maybe ([Text], (Int, Int), Maybe Int)
near now = Body.near now.whole.body

-- | With the cursor on the part of a number of what it shows.
onPart :: Int -> Reading -> Reading
onPart number now = fromMaybe now do
    path <- partOf number now.space.root
    guard (take 1 now.focuses /= [On path path])
    onThing path now

-- | With the cursor on the thing of a name, if there is one.
onNamed :: Text -> Reading -> Maybe Reading
onNamed called now = pathNamed called now.space.root >>= (`onThing` now)

onThing :: Path -> Reading -> Maybe Reading
onThing path now = (\(area, _) -> arriving (reach focus area now) focus now) <$> areaOf path now.space
  where
    focus = On path path

-- | Where a gap in an edited text is in all of it.
indexIn :: Text -> Gap -> Int
indexIn text gap = toIndex (Seq.fromList (Text.splitOn "\n" text)) (Pos (last gap.block) gap.index)

-- | The gap at an index of an edited text.
gapIn :: Path -> Text -> Int -> Gap
gapIn writing text index = let Pos row column = fromIndex (Seq.fromList (Text.splitOn "\n" text)) index in Gap (writing <> [row]) column

-- | What can be done with the things that the cursor is in, the innermost first, without those that the page is in.
around :: Reading -> [Map Text Change]
around now = [can | (focus, _, _) <- toList (focusOf now), Thing thing _ <- reverse (bodiesOn now.space.root (inmost focus) now.whole.body), not (isAround thing), let can = actions thing, not (Map.null can)]
  where
    inmost = \case
        In gap _ | Just (_, path) <- thingAt gap now.space -> path
        focus -> at focus

acted :: ([Map Text Change] -> Maybe Change) -> Reading -> Maybe Reading
acted act now = (\change -> let there = making (given (typedBefore now) change) now in steadied now (having there.space now){whole = there.whole, made = there.made}) <$> act (around now)

-- | With a change made, and the cursor where it was in what was there before.
making :: Change -> Reading -> Reading
making change now = let whole = now.whole.changedBy change in now{whole, made = now.made <> change, space = Space.showing whole.body now.space}

typeIn :: Text -> Reading -> Reading
typeIn text now = fromMaybe now (typing' now{made = mempty})
  where
    typing' = edited (typeText (Text.filter (/= '\r') (Text.replace "\t" "    " text)))

-- | With a text in place of all of the one that the cursor is in, which goes on being typed.
filled :: Text -> Reading -> Maybe Reading
filled text now = (\there -> there{typing = True, extending = False}) <$> edited (const (text, Selection (Text.length text) (Text.length text))) now{made = mempty}

-- | The text that the cursor is in after an edit, if it is one to edit.
edited :: Edit -> Reading -> Maybe Reading
edited edit now = do
    (value, text, selection) <- selectedText now
    let (new, Selection from to) = edit (text, selection)
        gapAt = gapIn value new
        focus = In (gapAt from) (gapAt to)
        there = if new == text then now else rewritten value new now
    (area, _) <- areaOf value there.space
    pure (arriving (foldMap (\gap -> [line | Just line <- [lineWith area gap]]) [gapAt from, gapAt to]) focus there{wanted = Nothing})

-- | With another text in the place of the one to edit at a path.
rewritten :: Path -> Text -> Reading -> Reading
rewritten path new now = making (mconcat [if language == Hidden then unkept (text $= new) else text $= new | Writing language text <- take 1 (writingsAt path now)]) now

writingAt :: Path -> Reading -> Maybe (Place Text)
writingAt path now = listToMaybe [text | Writing _ text <- writingsAt path now]

writingsAt :: Path -> Reading -> [Body]
writingsAt path now = [writing | writing@(Writing _ _) <- bodiesOn now.space.root path now.whole.body]

-- | An edit that takes away what is selected, or, where that isn't in one text to edit, what is of each that there is. The cursor is in the first text then.
cutting :: Edit -> Reading -> Maybe Reading
cutting edit now =
    edited edit now <|> do
        (focus, area, _) <- focusOf now
        values@(_ : _) <- Just (nub [found | line <- linesOver area focus, Just found <- [editedAt now.space.root line.block]])
        let selectedOf value text = case focus of
                On _ _ -> Selection 0 (Text.length text)
                In one other -> Selection (if value `isPrefixOf` one.block then indexIn text one else 0) (if value `isPrefixOf` other.block then indexIn text other else Text.length text)
            there = foldl' (\left (value, text) -> rewritten value (fst (cut (text, selectedOf value text))) left) now values
        Just case narrowed area LeftEdge focus of
            In one _ | Just (value, text) <- editedAt there.space.root one.block -> let character = characterAt text (indexIn text one) in focusing (In (gapIn value text character.start) (gapIn value text character.end)) there
            part -> focusing part there

-- | A key while text is typed. One that has nowhere to go is for the thing that is typed in, and else the app's.
whileTyping :: ([Map Text Change] -> Maybe Change) -> Key -> [Modifier] -> Reading -> (Reading, Answer)
whileTyping act key modifiers now = case (key, modifiers) of
    (KEsc, []) -> ((fromMaybe now (edited leaveInsert now)){typing = False}, Taken)
    (KEnter, []) | Nothing <- acted act now -> doing (typeText "\n")
    (KEnter, [MAlt]) -> doing (typeText "\n")
    (KBS, []) -> doing backspace
    (KChar character, []) -> doing (typeText (Text.singleton character))
    (KLeft, []) -> going (\_ place -> place - 1)
    (KRight, []) -> going (\_ place -> place + 1)
    (KHome, []) -> going (\text place -> fst (lineBounds text place))
    (KEnd, []) -> going (\text place -> snd (lineBounds text place))
    (KUp, []) -> vertically North
    (KDown, []) -> vertically South
    _
        | key `elem` [KPageUp, KPageDown], Just (_, area, _) <- focusOf now, Just scrolled <- scrolledByKey key modifiers area now -> (scrolled, Taken)
        | otherwise -> unused
  where
    unused = maybe (now, Unused) (,Taken) (acted act now)
    doing edit = maybe unused (,Taken) (edited edit now)
    going place = maybe unused (\done -> if done.focuses == now.focuses then unused else (done, Taken)) (edited (\(text, Selection _ end) -> let there = max 0 (min (Text.length text) (place text end)) in (text, Selection there there)) now)
    vertically direction = fromMaybe unused do
        (In _ gap, area, _) <- focusOf now
        (value, _) <- editedAt now.space.root gap.block
        line <- lineWith area gap
        far <- fst <$> now.wanted <|> columnOf now.space area LeftEdge gap gap
        let column = (far, snd line.column)
        next <- beyond direction column area line
        guard (value `isPrefixOf` next.block)
        let there = gapNear now.space far next
        pure (arriving [next] (In there there) now{wanted = Just column}, Taken)

-- | The key of vim's that does the same.
synonym :: Key -> Key
synonym = \case
    KLeft -> KChar 'h'
    KDown -> KChar 'j'
    KUp -> KChar 'k'
    KRight -> KChar 'l'
    KDel -> KChar 'x'
    other -> other

-- | What a key that scrolls does, by lines, half the area or nearly all of it. On a short sheet it scrolls the log.
scrolledByKey :: Key -> [Modifier] -> Area -> Reading -> Maybe Reading
scrolledByKey key modifiers sheet now =
    by <$> case (key, modifiers) of
        (KChar 'e', [MCtrl]) -> Just 1
        (KChar 'y', [MCtrl]) -> Just (-1)
        (KChar 'd', [MCtrl]) -> Just half
        (KChar 'u', [MCtrl]) -> Just (-half)
        (KChar 'f', [MCtrl]) -> Just page
        (KPageDown, []) -> Just page
        (KChar 'b', [MCtrl]) -> Just (-page)
        (KPageUp, []) -> Just (-page)
        _ -> Nothing
  where
    area = NonEmpty.last (sheetsOf sheet now.space)
    height = rowsIn now.space area
    half = max 1 (height `div` 2)
    page = max 1 (height - 2)
    by lines' = now{space = Space.scrolledBy area.path (fromIntegral lines' * Space.lineOf now.space) now.space}

directionOf :: Motion -> Maybe Direction
directionOf = \case
    LeftChar -> Just West
    RightChar -> Just East
    UpLine -> Just North
    DownLine -> Just South
    _ -> Nothing

-- | The cursor in another place, with lines in sight, the last of them for certain.
arriving :: [TextLine] -> Focus -> Reading -> Reading
arriving lines' focus now = focusing focus now{space = foldl' (flip revealed) now.space lines'}

-- | On the first line of an area or the last one, with a log and its short sheet as one, but not of what is selected in one of them.
toEnd :: Bool -> Focus -> Area -> Reading -> Reading
toEnd first focus sheet now = case if first then firstIn South column (map linesOf (unitsOf area.path area.flow area.path)) else firstIn North column (map linesOf (unitsOfBackwards area.path area.flow area.path)) of
    Nothing -> now
    Just line -> scrollingThere (reaching line now{wanted = if inColumn column line then Nothing else Just column})
  where
    sheets = if now.extending then pure sheet else sheetsOf sheet now.space
    area = if first then NonEmpty.last sheets else NonEmpty.head sheets
    column = fromMaybe (columnAt focus sheet now) now.wanted
    size = sizeOf sheet focus now
    scrollingThere there = if first then there else there{space = foldl' (\space one -> scrolledToEnd one.path space) there.space sheets}
    reaching line there
        | not now.extending = (arriving [line] (comingTo now.space area size (0, snd column) focus line) there){wantedSize = Just size}
        | otherwise = case focus of
            On one _ -> arriving [line] (On one (at (onValue now.space area (depthOf now.space area one) line))) there
            In one other
                | first -> extendedTo area (if overTexts focus && now.leading == RightEdge then one else other) (Gap line.block line.from) there
                | otherwise -> extendedTo area (if overTexts focus && now.leading == LeftEdge then other else one) (Gap line.block (line.from + Text.length line.text - 1)) there

-- | A selection of the one character at an end of another selection: at its right one, or if asked at its left one.
collapsed :: Bool -> Gap -> Gap -> Focus
collapsed left one other
    | one == other = In one other
    | left = In one one{index = one.index + 1}
    | otherwise = In other{index = max 0 (other.index - 1)} other

-- | So many neighbours further that way than a focus with a line at its edge there, or as many as there are: the last of them, whatever its size, and its line. Of what is large enough it is as much as the cursor wants.
further :: Direction -> Int -> (Double, Double) -> Size -> Space -> Area -> Focus -> TextLine -> Maybe (Focus, TextLine)
further direction count column size now area focus line = do
    guard (count > 0)
    next <- neighbour line
    let there = comingTo now area size column focus next
        edge = case there of
            On _ path -> fromMaybe next (edgeOf direction area path)
            In _ _ -> next
    further direction (count - 1) column size now area there edge <|> Just (there, next)
  where
    neighbour from =
        beyond direction column area from >>= \other -> case focus of
            On _ path | path `isPrefixOf` other.block -> neighbour other
            _ -> Just other

-- | The line of a value that is the last one that way.
edgeOf :: Direction -> Area -> Path -> Maybe TextLine
edgeOf direction area path = listToMaybe ((if direction == South then linesAbove else linesBelow) area path)

-- | From value to value.
moveOn :: Direction -> Int -> Path -> Path -> Area -> Reading -> Reading
moveOn direction count one path area now = fromMaybe now do
    line <- edgeOf direction area path
    let going = further direction count column size now.space area whole line
        beside = do
            guard (not now.extending)
            (_, sight) <- areaOf path now.space
            focus <- intoNext direction whole area sight line.place.left line now
            Just (goingOn (count - 1) direction (focusing focus now){wantedSize = Just size})
    (arrived <$> going) <|> beside
  where
    whole = On path path
    isAcross = direction `elem` [West, East]
    column = if isAcross then (0, 1 / 0) else fromMaybe (columnAt whole area now) now.wanted
    size = case sizeOf area whole now of
        Letter | now.extending -> Deep maxBound
        wanted -> wanted
    arrived (there, line) =
        let (lines', focus) = case there of
                On _ other -> (reachOf other, if now.extending then On one other else there)
                In _ _ -> ([line], there)
         in (arriving lines' focus now){wanted = if isAcross then Nothing else Just column, wantedSize = Just size}
    -- as much of it as there is room for, from the end that the cursor comes to
    reachOf there = reverse (take (rowsIn now.space area) ((if direction == North then linesAbove else linesBelow) area there))

-- | So many more that way, in the area that the cursor has come to.
goingOn :: Int -> Direction -> Reading -> Reading
goingOn count direction now = case focusOf now of
    Just (focus, area, _) | count > 0 -> case focus of
        On one other -> moveOn direction count one other area now
        In one other -> moveIn motion (Just count) False one other area now
    _ -> now
  where
    motion = case direction of
        West -> LeftChar
        East -> RightChar
        North -> UpLine
        South -> DownLine

-- | A selection from a place that stays to one that moves.
extendedTo :: Area -> Gap -> Gap -> Reading -> Reading
extendedTo area anchor there now
    | compared area there anchor == LT = arriving (toList (lineWith area there)) (In there anchor) now{leading = LeftEdge}
    | otherwise = arriving (toList (lineWith area (endingAt RightEdge anchor there))) (In anchor there) now{leading = RightEdge}

-- | In the text. A motion moves an end of the selection, the right one if it goes forward and the left one if it goes back, or the other one if Alt asks. Extending, only that end moves; else what it went by is selected. Of a selection over several texts it is always the end that went into another, which takes back what it goes back over: a text at a time, once it leaves the one that it is in.
moveIn :: Motion -> Maybe Int -> Bool -> Gap -> Gap -> Area -> Reading -> Reading
moveIn motion count opposite one other area now = case directionOf motion of
    Just direction | direction == North || direction == South -> vertically direction
    direction
        | isWordMotion -> case byWords (fromMaybe 1 count) gap of
            Just (from, there)
                | goesBack, textAround there.block /= textAround gap.block -> takingBack (textAround there.block) stay
                | otherwise -> going from there
            Nothing -> if opposite then stopped else stay
        | Just move <- endMove edge motion (fromMaybe 1 count) (blockText gap.block) (Selection begun.index begun.index) -> going begun gap{index = move.landing}
        | Just way <- direction, not now.extending, not opposite, Just line <- lineOf -> maybe (stay `orAcross` (way, line, column)) (\there -> to (inLine way there) stay) (beyond way (columnAt (In gap gap) area now) area line)
        | Seek _ _ <- motion -> stopped
        | otherwise -> stay
  where
    acrossTexts = now.extending && overTexts (In one other)
    edge = if acrossTexts then now.leading else edgeOfMove motion opposite
    goesBack = acrossTexts && edgeOfMove motion False /= edge
    (gap, anchor) = if edge == LeftEdge then (one, other) else (other, one)
    stay = now{wanted = if motion == LineEnd then (\line -> (1e9, snd line.column)) <$> lineOf else Nothing}
    stopped = if now.extending then stay else focusing (In gap gap) stay
    blockText = textOf . linesBelow area
    lineOf = lineWith area (endingAt edge one other)
    column = fromMaybe 0 (columnOf now.space area edge one other)
    going from to'
        | now.extending = extendedTo area anchor there stay
        | (a, b) == (one, other), one /= other = to (In there there) stay
        | otherwise = to (In a b) stay
      where
        (a, b) = if compared area from there == GT then (there, from) else (from, there)
        -- a thing among words is gone past whole
        there = case thingAt to' now.space of
            Just ((start, end), _) | to'.index /= start -> to'{index = if compared area to' from == LT then start else end}
            _ -> to'
    -- a letter further is what is beyond the space beside a thing
    begun = case motion of
        LeftChar | Just (end, _) <- spaceAt (gap.index - 1) -> gap{index = end}
        RightChar | Just (_, start) <- spaceAt gap.index -> gap{index = start}
        _ -> gap
    spaceAt = spaceIn now.space.fonts now.space.size now.space.root gap.block
    to focus = arriving (toList (lineAt focus)) focus
    lineAt = \case
        In a b -> lineWith area (if a == b then a else endingAt edge a b)
        On _ path -> listToMaybe (linesBelow area path)
    -- the other texts are all selected or not at all
    takingBack text there = maybe there (\end -> extendedTo area anchor end there) ((if edge == RightEdge then endOf else startOf) area text)

    isWordMotion = motion `elem` [NextWordStart, NextWordEnd, PrevWordStart, PrevWordEnd]
    isForward = edgeOfMove motion False == RightEdge
    -- where so many words on is, and from where on that is selected: in another text, from where it is entered. If there are fewer it is the last
    byWords left from = wordsFrom left (/= from) from
    wordsFrom left isAhead from = case drop (left - 1) stops of
        there : _ -> Just (from, there)
        []
            | (not opposite || acrossTexts), entrance : _ <- entrances -> if goesBack then Just (from, entrance) else wordsFrom (left - length stops) (\there -> now.extending || there /= entrance) entrance
            | otherwise -> (from,) <$> listToMaybe (reverse stops)
      where
        (within, others) = splitAt 1 (textsFrom from.block)
        stops = [there | there <- stopsIn (concat within), if isForward then compared area there from /= LT else compared area there from /= GT, isAhead there]
        entrances = [entrance | blocks'@(block : _) <- others, goesBack || any (not . null . wordStops motion . blockText) blocks', Just entrance <- [(if isForward then startOf else endOf) area (textAround block)]]
    -- at each word, and for those that go by where words start at the end of the text
    stopsIn blocks' = map NonEmpty.head (NonEmpty.group ([Gap block stop | block <- blocks', stop <- wordStops motion (blockText block)] <> [there | block <- take 1 blocks', Just there <- [outermost block]]))
    outermost block = case motion of
        NextWordStart -> endOf area (textAround block)
        PrevWordStart -> startOf area (textAround block)
        _ -> Nothing
    -- the paragraphs from one on, that way, by their texts
    textsFrom block = map toList (NonEmpty.groupBy ((==) `on` textAround) (dropWhile (/= block) (map NonEmpty.head (NonEmpty.group (map (.block) (if isForward then onwards else back))))))
      where
        (before, here) = split area.path area.flow block
        onwards = concatMap linesOf here
        back = concatMap (reverse . linesOf) (take 1 here <> before)

    inLine way line = case way of
        West -> onCharacter now.space (right line) line
        _ -> onCharacter now.space line.place.left line

    vertically direction = fromMaybe now do
        line <- lineOf
        let wanted@(far, _) = fromMaybe (column, snd line.column) now.wanted
            onwards = filter (inColumn wanted) (drop 1 (unfolded (beyond direction wanted area) line))
            there = now{wanted = Just wanted}
        Just case take (fromMaybe 1 count) (if goesBack then takeWhile ((== textAround line.block) . textAround . (.block)) onwards else onwards) of
            []
                | goesBack, next : _ <- onwards -> takingBack (textAround next.block) there
                | now.extending || opposite -> there
            rows@(_ : _)
                | now.extending -> extendedTo area anchor (Gap (last rows).block (under far (last rows))) there
                | goesBack || opposite -> arriving [last rows] (onCharacter now.space far (last rows)) there
            _ -> case further direction (fromMaybe 1 count) wanted Letter now.space area (In one other) line of
                Just (focus, last') -> (arriving [last'] focus there){wantedSize = Just Letter}
                Nothing -> there `orAcross` (direction, line, far)
    -- the right end goes after the character in the column, and the left one before it, or both to the end of a line that is shorter
    under far line
        | edge == RightEdge = if far == beforeLine then line.from else maybe line.from (+ 1) (characterUnder now.space.fonts far line)
        | otherwise = line.from + length (takeWhile ((<= far + 0.01) . snd) (characters now.space.fonts line))
    unfolded next first = first : maybe [] (unfolded next) (next first)

    orAcross there (direction, line, far) = fromMaybe there do
        (_, sight) <- if now.extending then Nothing else areaOf line.block now.space
        focus <- intoNext direction (In one other) area sight (max 0 far) line now
        Just (goingOn (fromMaybe 1 count - 1) direction (focusing focus there))

-- * What the cursor is on

-- | What is selected, or the whole lines that it is in: values and whole texts as their Markdown, and what is of a text as it is shown.
copying :: Bool -> Focus -> Area -> Space -> Text
copying whole focus area now = case focus of
    On one other
        | one == other -> written (copied now.root one)
        | otherwise -> written (blocks (map (copied now.root) (nub [at (onValue now area (depthOf now area one) line) | line <- linesOver area focus])))
    In one other -> together (map part (NonEmpty.groupBy ((==) `on` textAround . (.block)) (linesOver area focus)))
      where
        part lines'@(line NonEmpty.:| _) =
            let path = textAround line.block
                paragraphs = [(foldMap (.marker) (take 1 those), block, textOf those) | block <- nub (map (.block) (toList lines')), let those = linesBelow area block]
                shown = Text.intercalate "\n" [markerOf block marker <> Text.drop (if block == one.block then from text else 0) (if block == other.block then Text.take (to text) text else text) | (marker, block, text) <- paragraphs]
                isAll = one /= other && (path /= textAround one.block || Just one == startOf area path) && (path /= textAround other.block || Just other == endOf area path)
             in (lines', if whole then shown <> "\n" else fromMaybe shown (if isAll then (\source -> if unescaped (written source) == unescaped shown then shown else written source) <$> writtenAt now.root path else Nothing))
        -- of a list's items they are copied from their start on, if there are several
        markerOf block marker = if one.block /= other.block && (block /= one.block || one.index == 0) then marker else ""
        from text = if whole then fst (lineBounds text one.index) else one.index
        to text = if whole then snd (lineBounds text (max (if one.block == other.block then one.index else 0) (other.index - 1))) else other.index
        -- texts that stand side by side are no further apart than lines
        together = \case
            (lines', text) : rest@((below, _) : _) -> text <> (if NonEmpty.last lines' `isBeside'` NonEmpty.head below then "\n" else "\n\n") <> together rest
            rest -> foldMap snd rest
        isBeside' line next = line.unit == next.unit && next.place.top < bottom line - 0.5
  where
    written (Markdown text) = text
    unescaped = Text.filter (/= '\\')

-- | The lines from the start of what is selected to its end.
linesOver :: Area -> Focus -> [TextLine]
linesOver area focus = takeWhile ((/= GT) . past . (.block)) (dropWhile (not . (first `isPrefixOf`) . (.block)) (concatMap linesOf (snd (split area.path area.flow first))))
  where
    (one, other) = case focus of
        On a b -> (a, b)
        In a b -> (a.block, b.block)
    (first, final) = if readingOrder area.path area.flow one other == GT then (other, one) else (one, other)
    past block = if final `isPrefixOf` block then EQ else readingOrder area.path area.flow block final

-- | Where the link that the cursor is on leads, or the first link in sight of the value it is on.
linkUnder :: Focus -> Area -> Reading -> Maybe Text
linkUnder focus area now = case focus of
    In one _ -> lineWith area one >>= \line -> under (one.index - line.from) line.runs
    On _ path -> (\(_, sight) -> listToMaybe [url | (_, line) <- inSight area sight, path `isPrefixOf` line.block, Scene.Run{lead = Just (To url)} <- line.runs]) =<< areaOf path now.space
  where
    under index = \case
        run : rest
            | index < Text.length run.text -> case run.lead of Just (To url) -> Just url; _ -> Nothing
            | otherwise -> under (index - Text.length run.text) rest
        [] -> Nothing

-- * How it looks

-- | Where the cursor is while text is typed, if that is in sight.
caretPlace :: Reading -> Maybe Rectangle
caretPlace now = do
    guard now.typing
    let shown = scene now
    caret <- shown.caret
    pane <- Map.lookup caret.pane shown.panes
    Fill place _ <- Map.lookup (-1) pane.items
    Just (Scene.inWindow pane place)

-- | On the entry that the one with the focus answers, if it is there.
toAnswered :: Focus -> Reading -> Maybe Reading
toAnswered focus now = do
    (area, _) <- areaOf (at focus) now.space
    entry <- find (isIn focus) =<< area.entries
    answered <- find ((== entry.answers) . Just . (.name)) =<< area.entries
    line <- listToMaybe (linesBelow area answered.path)
    Just (arriving [line] (onValue now.space area 0 line) now){extending = False, wanted = Nothing}

-- | Whether a focus is on, in or around an entry.
isIn :: Focus -> Entry -> Bool
isIn focus entry = entry.path `isPrefixOf` at focus || at focus `isPrefixOf` entry.path

-- | The hairlines between the entries of a log that answer each other, those of the one that the cursor is in the darkest.
gutterOf :: Reading -> Area -> [Entry] -> Sight -> [Item]
gutterOf now area entries sight = [Fill place (if link.lower `elem` here || link.upper `elem` map Just here then Foreground else Muted) | link <- linksOf [(entry.name, entry.answers) | entry <- entries], place <- hairlines names width (sight.scrolled - far, sight.scrolled + area.place.height + far) link]
  where
    places = Map.fromList (zip (map (.path) entries) [0 ..])
    here = [place | Just (focus, _, _) <- [focusOf now], (entry, place) <- zip entries [0 ..], isIn focus entry]
    -- also those out of sight that are drawn
    far = max now.space.margin now.space.overlaid
    units' = [(unit.top, unit.pieces) | unit <- sight.placed] <> Space.nextTo far area sight
    pieces = [(place, start, piece) | (start, those) <- units', piece <- those, Just (path, place) <- [Map.lookupLE piece.path places], path `isPrefixOf` piece.path]
    -- up to where what stands aside ends, and else in the margin
    width = maximum (0 : [piece.left + piece.width | (_, _, piece) <- pieces, isAside now.space.root piece.path])
    names = Map.fromListWith (\_ first -> first) [(place, Rectangle (piece.left + line.left) (start + piece.top + line.top) line.width line.height) | (place, start, piece) <- pieces, Line{place = line} <- take 1 piece.block.items]

-- | In the margin on the side where lanes are, a line along all that one can go across from, with a dot at each entry where one parts. It is in a part for each of these, as what is over the foot of an entry stays when one goes across there.
marksOf :: Space -> Area -> Sight -> [Entry] -> Column -> [Item]
marksOf now area sight entries column' = concat [marks across (nub (map (.from) ways)) | (across, ways@(_ : _)) <- [(-6, column'.lanes.left), (area.place.width + 5, column'.lanes.right)]]
  where
    marks across names =
        let parting = [place | name <- names, place <- toList (placeOf =<< Map.lookup name places)]
            start = if length parting < length names then above else max above (minimum (map fst parting))
            cuts = start : filter (\foot -> foot > start && foot < end) (sort (map snd parting)) <> [end | end > start]
         in [Fill (Rectangle across top 1 (foot - top)) Foreground | (top, foot) <- zip cuts (drop 1 cuts)] <> [Fill (Rectangle (across - 1.5) (level - 1.5) 4 4) Foreground | (level, _) <- parting]
    above = sight.scrolled - max now.margin now.overlaid
    end = maximum (above : [unit.top + heightOf unit.pieces | unit <- sight.placed])
    places = Map.fromList (zip (map (.name) entries) entries)
    -- the middle of the first line, and the foot
    placeOf entry = (\foot -> (sight.scrolled + foot - sum [heightOf pieces | (_, pieces) <- unitsOf area.path area.flow entry.path] + Space.lineOf now / 2, sight.scrolled + foot)) <$> Space.footOf area sight entry.path

-- | What is in sight of each pane, by paragraph.
unitsIn :: Reading -> Map Int [Unit]
unitsIn now = Map.fromList [(number, map (unitOf (fold area.entries)) sight.placed) | (number, (area, sight)) <- paned now.space]
  where
    unitOf entries unit = Unit{entry = (.path) <$> find ((`isPrefixOf` unit.path) . (.path)) entries, pieces = snd (mapAccumL (\start piece -> let end = start + length piece.block.items in (end, [start .. end - 1])) unit.number unit.pieces)}

-- | What is in sight, with what the cursor is on under glass, and a trace of where it was in the other areas.
scene :: Reading -> Scene
scene now = Space.scene draw caret now.space
  where
    focused = (\(focus, area, _) -> (focus, area.path)) <$> focusOf now
    -- while text is typed the cursor is between two characters
    drawn = \case
        In _ end | now.typing -> In end end
        focus -> focus
    draw area sight = zip [-1, -2 ..] (concatMap fillsOf shown) <> zip [-500, -501 ..] (concat (marksOf now.space area sight <$> toList area.entries <*> toList area.column)) <> zip [-1000, -1001 ..] (foldMap (\entries -> gutterOf now area entries sight) area.entries) <> itemsIn sight
      where
        shown = [(drawn focus, isLive) | focus <- take 1 [focus | focus <- now.focuses, Just area.path == ((.path) . fst <$> areaOf (at focus) now.space)], let isLive = Just (focus, area.path) == focused, isLive || not isOneWith]
        -- a log and its short sheet have one cursor
        isOneWith = any (\(_, path) -> any ((== path) . (.path)) (sheetsOf area now.space)) focused
        lines' = [(unit, line) | unit <- sight.placed, line <- linesOf (unit.path, unit.pieces)]
        fillsOf (focus, live)
            | not live = [Trace places | places@(_ : _) <- [placesOf focus]]
            | now.typing = [Fill place Foreground | place <- placesOf focus]
            | otherwise = [Glass places | places@(_ : _) <- [placesOf focus]]
        placesOf = \case
            On one other -> case written' [(piece, Rectangle piece.left (unit.top + piece.top) piece.width piece.block.height) | unit <- sight.placed, piece <- unit.pieces, among area one other piece.path] of
                [] -> []
                places ->
                    let (left, high) = (minimum (map (.left) places) - Space.overhang, minimum (map (.top) places))
                        (end, low) = (maximum (map (\place -> place.left + place.width) places) + Space.overhang, maximum (map (\place -> place.top + place.height) places))
                     in [Rectangle left high (end - left) (low - high)]
            In one other -> [marked (unit.top + line.place.top) line from to | (unit, line) <- lines', Just (from, to) <- [selectedIn area one other line]]
        -- not over what is empty beside something else
        written' pieces = map snd (case filter (any isWritten . (.block.items) . fst) pieces of [] -> pieces; some -> some)
        isWritten = \case
            Line{runs} -> any (Text.any (not . isSpace) . (.text)) runs
            _ -> True
        marked top line from to
            | to > from = Rectangle (edge from) top (max 3 (end - edge from)) line.place.height
            -- between two letters there is only an edge
            | otherwise = Rectangle (edge from - 0.5) top 1 line.place.height
          where
            places = characters now.space.fonts line
            final = maybe line.place.left snd (listToMaybe (reverse places))
            -- a line break shows after its line, unless something else stands there
            crowded = or [other.place.left >= right line - 0.5 && other.place.top < bottom line - 0.5 && bottom other > line.place.top + 0.5 | (_, other) <- lines', other.unit == line.unit]
            edge index = maybe final fst (listToMaybe (drop index places))
            end
                | to > length places, not crowded = final + now.space.size / 3
                | to > from = maybe final snd (listToMaybe (drop (min to (length places) - 1) places))
                | otherwise = edge from
    caret = do
        (focus, area, sight) <- focusOf now
        (number, _) <- find ((== area.path) . (.path) . fst . snd) (paned now.space)
        line <- case focus of
            In _ gap -> lineWith area gap{index = characterOf gap}
            On _ path -> listToMaybe (linesBelow area path)
        unit <- find ((== line.unit) . (.path)) sight.placed
        Just Caret{pane = number, item = unit.number + line.number, character = Text.length line.marker + case focus of In _ gap -> characterOf gap - line.from; On _ _ -> 0}
    characterOf gap = if now.typing then gap.index else max 0 (gap.index - 1)
