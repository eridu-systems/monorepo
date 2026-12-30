-- | A body and what is kept of it from one body to the next: who its children are, and how they are laid out. A child with a name is the same one wherever its parent has it. Any other is as long as the parent gives an equal body for it, or a changed one in its place among those that are equal; what doesn't change is neither asked again what it shows nor laid out again.
module Hekhal.Internal.Layout.Node (
    Node (natural),
    renew,
    Path,
    bodiesOn,
    numbersAt,
    partOf,
    pathNamed,
    spelled,
    pathSpelled,
    isThing,
    isAside,
    writtenAt,
    copied,
    editedAt,
    thingIn,
    spaceIn,
    Flow,
    Piece (..),
    heightOf,
    units,
    backwards,
    split,
    unitsOf,
    unitsOfBackwards,
    readingOrder,
    Area (..),
    Entry (..),
    arrange,
    heightIn,
) where

import Data.Either (lefts)
import Data.List (genericLength, isPrefixOf, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Typeable (typeOf)
import Dub.Markdown (Markdown (..), blocks, link, literal, verbatim)
import Hekhal.Internal.Body (Body (..), Language (..), Leaf (..), Some (..), Way (..), Widget (actions, pressed), Words (..))
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Lanes (Column (..), columnIn)
import Hekhal.Internal.Layout.Document (Block (..), aside, baseStyle, clock, columnGap, document, lineHeight, moved, naturalWidth, printed, said, source, timeText, typed, wordsIn)
import Hekhal.Internal.Layout.Paragraph (Span (..))
import Hekhal.Internal.Layout.Paragraph qualified as Paragraph
import Hekhal.Internal.Memo (Table, at, tabulate)
import Hekhal.Internal.Numbered (Numbered, around, final, inOrder, numbered, onFinal, placed)
import Hekhal.Internal.Place (now)
import Hekhal.Internal.Shape (Fonts)
import Hekhal.Internal.Steps (Hop)
import Hekhal.Scene (Item (..), Lead (..), Rectangle (..))
import Hekhal.View qualified as View

data Node = Node
    { body :: Body
    -- ^ As its parent gave it. A later one that is equal to it has places in a later state.
    , lead :: Maybe Lead
    -- ^ What a click on its text does.
    , next :: Int
    -- ^ The number that no child has had.
    , children :: Numbered Node
    , natural :: Double
    -- ^ How wide it is with nothing broken.
    , flow :: Table Flow
    -- ^ In each width.
    }

-- | From the root, the number of the child at each step. The paragraphs of what runs on are numbered down from -1.
type Path = [Int]

-- | The numbers of the children of the node at a path, in order.
numbersAt :: Node -> Path -> [Int]
numbersAt root path = maybe [] (map fst . inOrder . (.children)) (descend path root)

descend :: Path -> Node -> Maybe Node
descend path node = case path of
    [] -> Just node
    number : rest -> placed number node.children >>= descend rest . snd

-- | The path of the part of a number of what a node shows.
partOf :: Int -> Node -> Maybe Path
partOf number node = case (node.body, inOrder node.children) of
    (Thing _ _, (inner, child) : _) -> (inner :) <$> partOf number child
    (_, children) -> listToMaybe [[found] | (found, _) <- drop number children]

-- | The path of the first thing of a name.
pathNamed :: Text -> Node -> Maybe Path
pathNamed called node = case node.body of
    Thing (Some value) _ | Body.name value == Just called -> Just []
    _ -> listToMaybe [number : path | (number, child) <- inOrder node.children, Just path <- [pathNamed called child]]

-- | A path by what the things on it are called, for as long as it is to be kept.
spelled :: Node -> Path -> [Hop]
spelled node = \case
    [] -> []
    number : rest -> case placed number node.children of
        Just (_, child@Node{body = Thing (Some value) _}) | Just called <- Body.name value -> Right called : spelled child rest
        Just (place, child) -> Left place : spelled child rest
        Nothing -> Left number : map Left rest

-- | The path of that, if there is such a thing.
pathSpelled :: Node -> [Hop] -> Maybe Path
pathSpelled node = \case
    [] -> Just []
    hop : rest -> case (hop, listToMaybe (filter (isIt hop) (zip [0 ..] (inOrder node.children)))) of
        (_, Just (_, (number, child))) -> (number :) <$> pathSpelled child rest
        (Left number, Nothing) -> Just (number : lefts rest)
        (Right _, Nothing) -> Nothing
  where
    isIt hop (place, (_, child)) = case (hop, child.body) of
        (Left there, _) -> place == there
        (Right called, Thing (Some value) _) -> Body.name value == Just called
        _ -> False

-- | The bodies on a path in a body, whose node is given, the outermost first.
bodiesOn :: Node -> Path -> Body -> [Body]
bodiesOn node path body =
    body : case path of
        [] -> []
        number : rest -> concat [bodiesOn child rest part | Just (place, child) <- [placed number node.children], part <- take 1 (drop place (within body))]
  where
    within = \case
        Thing _ inner -> [inner]
        Many _ bodies -> bodies
        _ -> []

isThing :: Node -> Path -> Bool
isThing root path = case (.body) <$> descend path root of
    Just (Thing _ _) -> True
    _ -> False

-- | Whether a path is of what stands aside, or in it.
isAside :: Node -> Path -> Bool
isAside node path = case (node.body, path) of
    (Leaf (Aside _), _) -> True
    (_, number : rest) -> any ((`isAside` rest) . snd) (placed number node.children)
    _ -> False

-- | The text at a path as it is written, if it isn't one to edit.
writtenAt :: Node -> Path -> Maybe Markdown
writtenAt root path =
    descend path root >>= \node -> case node.body of
        Leaf _ -> Just (written node)
        Many Along _ -> Just (written node)
        _ -> Nothing

-- | What is at a path, as text to copy.
copied :: Node -> Path -> Markdown
copied root path = foldMap written (descend path root)

written :: Node -> Markdown
written node = case node.body of
    Leaf leaf -> case leaf of
        Said text -> marked text
        Prose text -> text
        Print rows -> verbatim (Text.intercalate "\n" (map (foldMap (.text)) (rows :: [[View.Span]])))
        Time time -> literal (timeText time)
        Aside text -> marked text
    Writing Hidden text -> Markdown (dots (now text))
    Writing _ text -> Markdown (now text)
    Many Along _ -> Markdown (Text.unwords [text | (_, child) <- inOrder node.children, let Markdown text = written child, text /= ""])
    _ -> blocks (map (written . snd) (inOrder node.children))

marked :: Words -> Markdown
marked = \case
    Words text -> literal text
    Bold text -> within "**" text
    Italic text -> within "*" text
    Code text -> within "`" text
    Quiet text -> marked text
    Wet text -> marked text
    Link url text -> link (marked text) url
    Together texts -> foldMap marked texts
  where
    within mark text = case marked text of
        "" -> ""
        inner -> mark <> inner <> mark

-- | The text to edit that a block is a line of, and its path.
editedAt :: Node -> Path -> Maybe (Path, Text)
editedAt root block = case (.body) <$> descend path root of
    Just (Writing _ text) -> Just (path, now text)
    _ -> Nothing
  where
    path = take (length block - 1) block

-- | The node of a body that comes after another. A size is that of prose.
renew :: Fonts -> Double -> Maybe Node -> Body -> Node
renew fonts size = renewed False Nothing
  where
    -- what can be done with a whole row isn't seen on it, only what can be with a thing in a line, or one that is there for that
    renewed inLine lead old body = case old of
        Just node | node.lead == lead, node.body == body -> node
        _ -> case body of
            Thing (Some value) inner -> nodeOf 1 [(0, renewed inLine (if (inLine || pressed value) && not (Map.null (actions value)) then Just Acts else lead) (snd <$> listToMaybe known) inner)]
            Many way bodies -> uncurry nodeOf (mapAccumL (nextOf (isLine way)) (maybe 0 (.next) before) (matched known bodies))
            _ -> nodeOf 0 []
      where
        before = if maybe False (alike body . (.body)) old then old else Nothing
        known = foldMap (inOrder . (.children)) before
        nodeOf next children = Node{body, lead, next, children = numbered children, natural = naturalOf fonts size body lead children, flow = tabulate (flowOf fonts size body lead children . fromIntegral)}
    nextOf inLine next = \case
        New body -> (next + 1, (next, renewed inLine Nothing Nothing body))
        Changed (number, node) body -> (next, (number, renewed inLine Nothing (Just node) body))
        Same child -> (next, child)

isLine :: Way -> Bool
isLine = \case
    Along -> True
    Sideways _ -> True
    _ -> False

-- | Whether one can be a change of the other. Between those of different kinds nothing would be left of what the cursor was on.
alike :: Body -> Body -> Bool
alike one other = case (one, other) of
    (Thing (Some value) _, Thing (Some value') _) -> typeOf value == typeOf value'
    (Many way _, Many way' _) -> isLine way == isLine way'
    (Leaf _, Leaf _) -> True
    (Writing _ _, Writing _ _) -> True
    _ -> False

data Match = New Body | Changed (Int, Node) Body | Same (Int, Node)

-- | What the new bodies are of the children there were.
matched :: [(Int, Node)] -> [Body] -> [Match]
matched = aroundEqual matchedByName

-- | With those that are equal at the start and at the end matched, which is all that most changes leave to do.
aroundEqual :: ([(Int, Node)] -> [Body] -> [Match]) -> [(Int, Node)] -> [Body] -> [Match]
aroundEqual between children bodies = map Same start <> between (reverse childrenBefore) (reverse bodiesBefore) <> map Same (reverse end)
  where
    (start, childrenAfter, bodiesAfter) = common children bodies
    (end, childrenBefore, bodiesBefore) = common (reverse childrenAfter) (reverse bodiesAfter)
    common (child : olds) (new : news) | (snd child).body == new = let (same, olds', news') = common olds news in (child : same, olds', news')
    common olds news = ([], olds, news)

matchedByName :: [(Int, Node)] -> [Body] -> [Match]
matchedByName children bodies = together named (matchedByPlace [child | child <- children, isNothing (nameOf (snd child).body)] [body | (Nothing, body) <- named])
  where
    named = snd (mapAccumL byName (Map.fromListWith (flip (<>)) [(called, [child]) | child <- children, Just called <- [nameOf (snd child).body]]) bodies)
    byName left body = case nameOf body of
        Nothing -> (left, (Nothing, body))
        Just called -> case Map.lookup called left of
            Just (child : others) -> (Map.insert called others left, (Just (if (snd child).body == body then Same child else Changed child body), body))
            _ -> (left, (Just (New body), body))
    together ((Just match, _) : later) others = match : together later others
    together ((Nothing, _) : later) (match : others) = match : together later others
    together _ _ = []
    nameOf = \case
        Thing (Some value) _ -> (typeOf value,) <$> Body.name value
        _ -> Nothing

matchedByPlace :: [(Int, Node)] -> [Body] -> [Match]
matchedByPlace = aroundEqual middle
  where
    middle olds news
        | null olds || null news = pairs olds news
        | Just (old, new) <- nearest = pairs (take old olds) (take new news) <> [Same (olds !! old)] <> middle (drop (old + 1) olds) (drop (new + 1) news)
        | otherwise = pairs (take reach olds) (take reach news) <> middle (drop reach olds) (drop reach news)
      where
        nearest = listToMaybe [(old, new) | distance <- [0 .. 2 * reach - 2], old <- [0 .. distance], let new = distance - old, Just True == ((==) <$> ((.body) . snd <$> nth old olds) <*> nth new news)]
    -- how far apart equal ones are looked for, so that lists with nothing in common cost no more than their length
    reach = 64 :: Int
    nth :: Int -> [a] -> Maybe a
    nth index list = if index < reach then listToMaybe (drop index list) else Nothing
    pairs olds = \case
        new : news | (_, child : later) <- break (alike new . (.body) . snd) olds -> Changed child new : pairs later news
        new : news -> New new : pairs olds news
        [] -> []

-- | Of what runs on, a paragraph of the children that are words, with the characters of it that are each one's, or a child that is something else.
data Part = Paragraph [[Span]] [((Int, Int), Path)] | Apart (Int, Node)

partsOf :: Fonts -> Double -> [(Int, Node)] -> [(Int, Part)]
partsOf fonts size = zipWith countedDown [-1, -2 ..] . go
  where
    countedDown below part = case part of
        Paragraph _ _ -> (below, part)
        Apart (number, _) -> (number, part)
    go children = case break (isNothing . spansOf . snd) children of
        ([], []) -> []
        ([], other : rest) -> Apart other : go rest
        (words', rest) -> uncurry Paragraph (foldl' followed ([[]], []) [(number : path, spans) | (number, child) <- words', Just (path, spans) <- [spansOf child]]) : go rest
    spansOf node = case (node.body, inOrder node.children) of
        (Leaf (Said text), _) -> Just ([], wordsIn fonts (baseStyle size) node.lead text)
        (Thing _ _, (number, inner) : _) -> (\(path, spans) -> (number : path, spans)) <$> spansOf inner
        _ -> Nothing
    followed (before, places) (path, spans)
        | isEmpty spans = (before, places)
        | isEmpty before = (spans, [((0, sizeOf spans), path)])
        | otherwise =
            -- the dents of controls are in the space around them
            let blank = if any isThing' (path : map snd (take 1 (reverse places))) then "  " else " "
                start = sizeOf before + Text.length blank
             in (joined blank before spans, places <> [((start, start + sizeOf spans), path)])
    isEmpty = all (all (Text.null . (.text)))
    sizeOf = Text.length . Text.intercalate "\n" . map (foldMap (.text))
    joined blank before after = init before <> [last before <> [Span (baseStyle size) blank Nothing] <> concat (take 1 after)] <> drop 1 after

-- | Whether what is at a path from a paragraph is a thing, and not only words.
isThing' :: Path -> Bool
isThing' = (> 1) . length

-- | The thing in a paragraph that has a character of it, and which characters are its own.
thingIn :: Fonts -> Double -> Node -> Path -> Int -> Maybe ((Int, Int), Path)
thingIn fonts size root block index = listToMaybe [(range, take (length block - 1) block <> place) | (range@(from, to), place) <- placesIn fonts size root block, from <= index, index < to, isThing' place]

-- | Where the space beside a thing in a paragraph begins and ends, if a character is of that.
spaceIn :: Fonts -> Double -> Node -> Path -> Int -> Maybe (Int, Int)
spaceIn fonts size root block index = listToMaybe [(end, start) | (((_, end), path), ((start, _), path')) <- zip places (drop 1 places), end <= index, index < start, isThing' path || isThing' path']
  where
    places = placesIn fonts size root block

-- | Which characters of a paragraph are of what, by its path from there.
placesIn :: Fonts -> Double -> Node -> Path -> [((Int, Int), Path)]
placesIn fonts size root block = fromMaybe [] do
    node <- descend (take (length block - 1) block) root
    Paragraph _ places <- lookup (last block) (partsOf fonts size (if runsOn node then inOrder node.children else []))
    Just places
  where
    runsOn node = case node.body of
        Many Along _ -> True
        _ -> False

naturalOf :: Fonts -> Double -> Body -> Maybe Lead -> [(Int, Node)] -> Double
naturalOf fonts size body lead children = case body of
    Leaf leaf -> case leaf of
        Said text -> widestLine (wordsIn fonts (baseStyle size) lead text)
        Aside text -> widestLine (wordsIn fonts (baseStyle size) lead text)
        Prose text -> naturalWidth fonts (baseStyle size) text
        _ -> widestBlock
    Writing _ _ -> widestBlock
    Many (Sideways shares) _ -> maximum (0 : [child.natural / fromIntegral share | (share, (_, child)) <- zip shares children, share > 0]) * fromIntegral (sum shares) + gaps size children
    Many Along _ -> maximum (0 : [case part of Paragraph text _ -> widestLine text; Apart (_, child) -> child.natural | (_, part) <- partsOf fonts size children])
    _ -> maximum (0 : map ((.natural) . snd) children)
  where
    widestLine = maximum . (0 :) . map (Paragraph.naturalWidth fonts)
    widestBlock = maximum (0 : [place.left + place.width | block <- blocksOf fonts size body lead 1e6, Line{place} <- block.items])

-- | What has no children, in a width.
blocksOf :: Fonts -> Double -> Body -> Maybe Lead -> Double -> [Block]
blocksOf fonts size body lead width = case body of
    Leaf leaf -> case leaf of
        Said text -> [said fonts width size (wordsIn fonts (baseStyle size) lead text)]
        Prose text -> document fonts width (baseStyle size) text
        Print rows -> printed fonts width size rows
        Time time -> clock fonts size time
        Aside text -> aside fonts width size (wordsIn fonts (baseStyle size) lead text)
    Writing Natural text -> slot (typed fonts width size (now text))
    Writing Haskell text -> slot (source fonts width size (now text))
    Writing Hidden text -> slot (typed fonts width size (dots (now text)))
    _ -> []
  where
    slot inner =
        let roomy = [Block{height = above + block.height + below, items = map (moved 0 above) block.items} | (above, below, block) <- zip3 (rim : repeat 0) (map (const 0) (drop 1 inner) <> [rim]) inner]
            heights = map (.height) roomy
         in zipWith (\start Block{height, items} -> Block{height, items = items <> [Slot (Rectangle 0 (-start) width (sum heights))]}) (scanl (+) 0 heights) roomy

-- | The room for its dent above and below a text to edit, so that another one right under it is apart from it.
rim :: Double
rim = 3

-- | As many as there are characters, on the same lines.
dots :: Text -> Text
dots = Text.map \character -> if character == '\n' then character else '•'

-- | What is side by side, with the first lines on one baseline.
levelled :: [[Piece]] -> [[Piece]]
levelled cells = [maybe cell (\baseline -> map (movedBy 0 (lowest - baseline)) cell) (baselineOf cell) | cell <- cells]
  where
    lowest = maximum (0 : mapMaybe baselineOf cells)
    baselineOf cell = listToMaybe [piece.top + baseline | piece <- cell, Line{baseline} <- piece.block.items]

-- | What scrolls: units one under another, which are as lazy as what they are of. A unit is laid out in one piece.
data Flow = Flow (Numbered Flow) | Unit [Piece]

-- | A paragraph of a text, or another block of one, and where it is in its unit and how much room it has. Its path is that of the text and its number in it.
data Piece = Piece {path :: Path, left :: Double, top :: Double, width :: Double, block :: Block}

heightOf :: [Piece] -> Double
heightOf pieces = maximum (0 : [piece.top + piece.block.height | piece <- pieces])

movedBy :: Double -> Double -> Piece -> Piece
movedBy right down Piece{path, left, top, width, block} = Piece{path, left = left + right, top = top + down, width, block}

beneath :: Path -> Piece -> Piece
beneath parent Piece{path, left, top, width, block} = Piece{path = parent <> path, left, top, width, block}

-- | The units of a flow whose own path is given, with what they are of by path.
units :: Path -> Flow -> [(Path, [Piece])]
units parent = \case
    Unit pieces -> [(parent, map (beneath parent) pieces)]
    Flow children -> eachOf units parent (inOrder children)

-- | From the last to the first.
backwards :: Path -> Flow -> [(Path, [Piece])]
backwards parent = \case
    Unit pieces -> [(parent, map (beneath parent) pieces)]
    Flow children -> eachOf backwards parent (reverse (inOrder children))

eachOf :: (Path -> Flow -> [unit]) -> Path -> [(Int, Flow)] -> [unit]
eachOf order parent children = concat [order (parent <> [number]) child | (number, child) <- children]

-- | The units before the one with a path in it, the nearest first, and those from it on. For a path that is gone, it is as near to it as its parents are.
split :: Path -> Flow -> Path -> ([(Path, [Piece])], [(Path, [Piece])])
split root whole target = go root whole (drop (length root) target)
  where
    go parent flow path = case (flow, path) of
        (Flow children, number : rest)
            | Just (before, child, after) <- around number children ->
                let (one, other) = go (parent <> [number]) child rest
                 in (one <> eachOf backwards parent before, other <> eachOf units parent after)
        _ -> ([], units parent flow)

-- | The units that a path has a part in, from the first or from the last.
unitsOf, unitsOfBackwards :: Path -> Flow -> Path -> [(Path, [Piece])]
unitsOf = unitsBy units
unitsOfBackwards = unitsBy backwards

unitsBy :: (Path -> Flow -> [(Path, [Piece])]) -> Path -> Flow -> Path -> [(Path, [Piece])]
unitsBy order root whole target = go root whole (drop (length root) target)
  where
    go parent flow path = case (flow, path) of
        (Flow children, number : rest) -> maybe [] (\(_, child) -> go (parent <> [number]) child rest) (placed number children)
        _ -> order parent flow

-- | Which of two paths is read first.
readingOrder :: Path -> Flow -> Path -> Path -> Ordering
readingOrder root whole one other = go whole (drop (length root) one) (drop (length root) other)
  where
    go (Flow children) (a : as) (b : bs)
        | a == b = maybe EQ (\(_, child) -> go child as bs) (placed a children)
        | Just place <- placeOf a, all (place <) (placeOf b) = LT
        | otherwise = GT
      where
        placeOf number = fst <$> placed number children
    go (Unit pieces) as bs = compare (place as) (place bs)
      where
        place path = length (takeWhile (not . (path `isPrefixOf`) . (.path)) pieces)
    go _ as bs = compare as bs

flowOf :: Fonts -> Double -> Body -> Maybe Lead -> [(Int, Node)] -> Double -> Flow
flowOf fonts size body lead children width = case body of
    Thing _ _ -> stacked
    Many way _ -> case way of
        Sideways shares -> Unit (concat (levelled [map (movedBy left 0) (piecesOf wide child) | (left, wide, child) <- beside size width shares children]))
        Along -> flowing [(number, case part of Paragraph text _ -> alone (said fonts width size text); Apart (_, child) -> flowIn child) | (number, part) <- partsOf fonts size children]
        Over -> Unit (concatMap (piecesOf width) children)
        _ -> stacked
    _ -> flowing (zip [0 ..] (map alone (blocksOf fonts size body lead width)))
  where
    stacked = flowing [(number, flowIn child) | (number, child) <- children]
    flowing = Flow . numbered
    flowIn child = child.flow `at` ceiling width
    alone block = Unit [Piece{path = [], left = 0, top = 0, width, block}]

-- | A child in a width, in one piece.
piecesOf :: Double -> (Int, Node) -> [Piece]
piecesOf width (number, node) = concat (zipWith (\top (_, pieces) -> map (movedBy 0 top . beneath [number]) pieces) (scanl (+) 0 (map (heightOf . snd) inside)) inside)
  where
    inside = units [] (node.flow `at` ceiling width)

-- | Where things side by side begin and how wide they are, by their shares of a width. A width is whole, as text is laid out in whole ones, and would end outside of any other.
beside :: Double -> Double -> [Int] -> [child] -> [(Double, Double, child)]
beside size width shares children = zip3 (scanl (\left wide -> left + wide + columnGap size) 0 widths) widths children
  where
    widths = divided shares (max 0 (width - gaps size children))

-- | Whole parts of a length, by their shares.
divided :: [Int] -> Double -> [Double]
divided shares length' = map fromIntegral (zipWith (-) (drop 1 ends) ends)
  where
    ends = [(floor length' :: Int) * before `div` max 1 (sum shares) | before <- scanl (+) 0 shares]

-- | The gaps between things side by side, together.
gaps :: Double -> [child] -> Double
gaps size children = columnGap size * max 0 (genericLength children - 1)

-- | A place in the window that scrolls by itself. A log has entries, and a column if it forks. What there is to write on at the end of a log is on a short sheet, which has an edge so far down the window: the log goes under that.
data Area = Area {path :: Path, place :: Rectangle, flow :: Flow, entries :: Maybe [Entry], column :: Maybe Column, edge :: Maybe Double}

-- | An entry of a log that has a name, and which it answers.
data Entry = Entry {path :: Path, name :: Text, answers :: Maybe Text}

-- | What there is to write on at the end of a log: the last thing in it, if that ends in a text to edit, and where that is.
slotIn :: Node -> Maybe (Path, Node)
slotIn node = do
    (number, child) <- final node.children
    case child.body of
        Many (Under Nothing) _ -> (\(path, slot) -> (number : path, slot)) <$> slotIn child
        _ -> if endsInText child then Just ([number], child) else Nothing
  where
    endsInText child = case child.body of
        Writing _ _ -> True
        _ -> any (endsInText . snd) (final child.children)

-- | How high a node is in a place, which is worked out no further than the place is high.
heightIn :: Rectangle -> Node -> Double
heightIn place node = min place.height (enough (map (heightOf . snd) (units [] (node.flow `at` ceiling place.width))))
  where
    enough heights = case dropWhile (< place.height) (scanl (+) 0 heights) of
        reached : _ -> reached
        [] -> sum heights

-- | The areas of a body that has a place to itself, with short sheets or not. What divides it does so all the way, in height by whole lines; anything else is one area. A short sheet comes before its log, and is up to half as high as there is room.
arrange :: Fonts -> Double -> Bool -> Rectangle -> Node -> [Area]
arrange fonts size hasSheets = go []
  where
    line = lineHeight fonts (baseStyle size)
    go path place node = case (node.body, inOrder node.children) of
        (Thing _ _, (number, inner) : _) -> go (path <> [number]) place inner
        (Many (Sideways shares) _, children) -> concat [go (path <> [number]) (Rectangle (place.left + left) place.top width place.height) child | (left, width, (number, child)) <- beside size place.width shares children]
        (Many (Downwards shares) _, children) ->
            let heights = map (* line) (divided shares (place.height / line + 0.01))
             in concat [go (path <> [number]) (Rectangle place.left (place.top + top) place.width height) child | (top, height, (number, child)) <- zip3 (scanl (+) 0 heights) heights children]
        (Many (Under (Just ties)) _, children) ->
            let column = if ties.lanes == mempty then Nothing else Just (columnIn size place.width ties.lanes)
                aside' = if maybe 1 (.count) column == 1 then 0 else columnGap size
                there = maybe place (\it -> Rectangle (place.left + fromIntegral it.place * it.apart + aside') place.top (max 0 (it.apart - 2 * aside')) place.height) column
                whole = (areaIn there){entries = Just (concatMap (entriesIn ties.answers path) children), column}
             in case if hasSheets then slotIn node else Nothing of
                    Nothing -> [whole]
                    Just (inside, slot) ->
                        let high = heightIn (from there.top (there.height / 2)) slot
                            top = there.top + there.height - high
                            edge = max there.top (top - line + rim)
                            from = Rectangle there.left `flip` there.width
                         in [ Area{path = path <> inside, place = from top high, flow = slot.flow `at` ceiling there.width, entries = Nothing, column = Nothing, edge = Just edge}
                            , whole{place = from there.top (edge - there.top), flow = without inside whole.flow}
                            ]
        _ -> [areaIn place]
      where
        areaIn there = Area{path, place = there, flow = node.flow `at` ceiling there.width, entries = Nothing, column = Nothing, edge = Nothing}
    without inside flow = case (inside, flow) of
        (_ : rest, Flow children) -> Flow (onFinal (\child -> if null rest then Nothing else Just (without rest child)) children)
        _ -> flow
    entriesIn answered path (number, child) = case child.body of
        Thing (Some value) _ | Just called <- Body.name value -> [Entry{path = path <> [number], name = called, answers = Map.lookup called answered}]
        Many (Under Nothing) _ -> concatMap (entriesIn answered (path <> [number])) (inOrder child.children)
        _ -> []
