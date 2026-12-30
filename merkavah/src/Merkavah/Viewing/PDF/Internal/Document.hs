-- | A trace's pages as Markdown, with an account of every glyph.
module Merkavah.Viewing.PDF.Internal.Document (Page (..), Reason (..), document, markdownOf) where

import Data.Bifunctor (bimap)
import Data.Char (isAlpha, isDigit)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Blocks (Block (..), Places (..), blocks, documentOf)
import Merkavah.Viewing.PDF.Internal.Box
import Merkavah.Viewing.PDF.Internal.Figures (figureOf, figures)
import Merkavah.Viewing.PDF.Internal.Lines (Line (..))
import Merkavah.Viewing.PDF.Internal.Lines qualified as Lines
import Merkavah.Viewing.PDF.Internal.Links (Link (..))
import Merkavah.Viewing.PDF.Internal.Passes (assembled)
import Merkavah.Viewing.PDF.Internal.Structure (structured)
import Merkavah.Viewing.PDF.Internal.Symbols (Font (..), fontOf)
import Merkavah.Viewing.PDF.Internal.Text (Formula)
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), Glyph (..), Rule (..), holds, hull, meets)
import Merkavah.Viewing.PDF.Internal.Trace qualified as Trace

data Page = Page
    { number :: Int
    , width, height :: Double
    , blocks :: [Block]
    , figures :: [Area]
    , leftOut :: Map Reason [Glyph]
    , lost :: [Glyph]
    -- ^ those that are neither in the blocks nor left out, which is a mistake here
    , glyphs :: Int
    , formulas :: [Formula]
    }

-- | Why a glyph isn't in a page's text.
data Reason
    = InFigure
    | -- | such as arXiv's stamp in the margin, or what several pages have there
      Turned
    | -- | drawn a second time in its place, as some programs make bold letters or shadows
      Repeated
    | -- | a head or foot that several pages have, or a page's number
      RunningHead
    | -- | the Markdown says where
      Unread
    deriving stock (Eq, Ord, Show)

-- | Of the pages with the links on each.
document :: Map Int [Link] -> [Trace.Page] -> [Page]
document links traced = zipWith made (map withoutMargins read') kept
  where
    fonts = Map.fromSet fontOf (Set.fromList [g.font | page <- traced, g <- page.glyphs])
    fontNamed name = Map.findWithDefault (fontOf name) name fonts
    read' = map (reading isTeX fontNamed) traced
    running = runningOf (map (.lines) read')
    kept = [List.partition (\l -> not (isRunning isFirst (edgesOf page.lines) l)) page.lines | (isFirst, page) <- zip (True : repeat False) read']
    -- a paper's title is on the first page what a running head is on the others
    isRunning isFirst edges l = case atEdge edges l of
        Just edge@(isTop, key) -> not (isFirst && isTop) && (edge `Set.member` running || key == "" && isPageNumber l)
        Nothing -> False
    -- and not a row of a table
    isPageNumber l = Text.length (Text.filter isDigit l.plain) < 5
    context = documentOf (map fst kept)
    -- turned text that several pages have
    margins = Map.keysSet (Map.filter (> 1) (Map.fromListWith (+) [(key, 1 :: Int) | page <- read', key <- List.nub (map lettersOf page.turned)]))
    withoutMargins page = let (known, own) = List.partition (\run -> isTeX || lettersOf run `Set.member` margins) page.turned in page{turned = own, leftOut = Map.insert Turned (concat known) page.leftOut}
    lettersOf = Text.filter isAlpha . Text.concat . map (.unicode)
    isTeX = any (.isTeX) fonts
    made page (body, heads) =
        Page
            { number = page.traced.number
            , width = page.traced.width
            , height = page.traced.height
            , blocks = found
            , figures = page.figures
            , leftOut = leftOut
            , lost = [g | g <- seen, g.order `Set.notMember` accounted]
            , glyphs = length seen
            , formulas = concatMap (.formulas) found
            }
      where
        seen = visible page.traced
        place = placeOn page.traced.number page.traced.height
        places = Places{named = place, addressAt = \area -> listToMaybe [link.address | link <- Map.findWithDefault [] page.traced.number links, holds link.area ((area.left + area.right) / 2, (area.bottom + area.top) / 2)]}
        found = let (notes, others) = List.partition (.isNote) (foldl' insert text (pictures <> [(turnedBlock run, g.order) | run@(g : _) <- page.turned])) in others <> notes
        text
            | page.isTagged = structured context places page.linesOf (blocks context places) [g | g <- page.text, g.order `Set.notMember` headMarks]
            | otherwise = blocks context places body
        -- where the file draws them
        pictures = [(Block{text = "[figure, " <> place area <> "]", marks = [], formulas = [], isNote = False}, order) | area <- page.figures, order : _ <- [List.sort ([p.order | p <- page.traced.pictures, p.area `meets` area] <> [g.order | g <- page.traced.glyphs, holds area (g.x, g.y)])]]
        insert some (block, order) = let (before, after) = List.span (\b -> maximum (0 : b.marks) < order) some in before <> (block : after)
        turnedBlock run = Block{text = Text.concat (zipWith (\before g -> (if maybe False (`isApart` g) before then " " else "") <> g.unicode) (Nothing : map Just run) run), marks = map (.order) run, formulas = [], isNote = False}
        leftOut = Map.filter (not . null) (Map.insertWith (<>) RunningHead [g | g <- page.traced.glyphs, g.order `Set.member` headMarks] page.leftOut)
        headMarks = Set.fromList (concatMap (\l -> concatMap (.marks) l.boxes) heads)
        accounted = Set.fromList (concatMap (.marks) found <> map (.order) (concat (Map.elems leftOut)))

-- | A page as Markdown, with what isn't in it.
markdownOf :: Page -> Text
markdownOf page
    | page.glyphs == 0 = "[page " <> number <> " has no text" <> (if null page.figures then "" else ", only a picture") <> "]"
    | otherwise = Text.intercalate "\n\n" (filter (not . Text.null) (map (.text) page.blocks) <> [unread some | Just some <- [NonEmpty.nonEmpty page.lost]])
  where
    number = Text.pack (show page.number)
    unread some = "[" <> Text.pack (show (length some)) <> " characters not read, " <> placeOn page.number page.height (hull (fmap (\g -> Area{left = g.x, bottom = g.y, right = g.x + g.advance, top = g.y + g.size}) some)) <> "]"

-- | Where something is, for the reader: from the upper left corner, as in the images that are made of pages.
placeOn :: Int -> Double -> Area -> Text
placeOn number height area = "page " <> shown (fromIntegral number) <> ", box " <> Text.intercalate "," (map shown [area.left, height - area.top, area.right, height - area.bottom])
  where
    shown = Text.pack . show . (round :: Double -> Int)

-- | Spaces are no glyphs: some programs write them, but TeX doesn't.
visible :: Trace.Page -> [Glyph]
visible page = filter (not . Text.all (\c -> c == ' ' || c == '\xa0') . (.unicode)) page.glyphs <> filter (Text.null . (.unicode)) page.glyphs

-- | A page's text, with how to make lines of any part of it.
data Reading = Reading {traced :: Trace.Page, figures :: [Area], leftOut :: Map Reason [Glyph], text :: [Glyph], linesOf :: [Glyph] -> [Line], lines :: [Line], turned :: [[Glyph]], isTagged :: Bool}

reading :: Bool -> (Text -> Font) -> Trace.Page -> Reading
reading isTeX font traced = Reading{traced, figures = areas, leftOut = Map.fromList [(InFigure, inside), (Repeated, repeated)], text, linesOf = linesFrom [], lines = linesFrom rules text, turned = turnedRuns aside, isTagged}
  where
    areas = figures isTeX traced
    (seen, repeated) = if isTeX then (visible traced, []) else withoutShadows (visible traced)
    isTagged = not isTeX && 2 * length (filter (not . null . (.within)) seen) > length seen
    -- a line of text is in a figure as a whole, or not at all. What isn't TeX's has text over pictures, unless its tags say that it is theirs.
    (inside, outside)
        | isTeX = bimap concat concat (List.partition (\run -> any (\area -> all (\g -> holds area (g.x + g.advance / 2, g.y)) run) areas) (runsOf seen))
        | otherwise = bimap concat concat (List.partition (\run -> all (maybe False (`Set.member` drawn) . figureOf) run && not (isCaption run)) (runsOf seen))
    -- some have a table alone in what they call a figure
    drawn = Set.fromList [figure | g <- seen, Just figure <- [figureOf g], any (`holds` (g.x, g.y)) areas]
    isCaption run = let t = Text.concat (map (.unicode) run) in "Fig" `Text.isPrefixOf` t && Text.any isDigit t
    (text, aside) = List.partition (.level) outside
    rules = [r | r <- traced.rules, not (isTeX && any (`holds` ((r.left + r.right) / 2, r.y)) areas)]
    -- the passes for formulas are for what has a font of mathematics in it
    linesFrom bars glyphs
        | isTeX || any (\g -> (font g.font).isMathematical) glyphs = Lines.linesOf False (assembled (ordered (map (\g -> ofGlyph (font g.font) g) glyphs <> map ofRule bars)))
        | otherwise = Lines.linesOf True (ordered (map (\g -> ofCharacter (font g.font) g) glyphs <> map ofRule bars))
    ordered = List.sortOn (take 1 . (.marks))

-- | Turned glyphs, as many as follow each other in the file.
turnedRuns :: [Glyph] -> [[Glyph]]
turnedRuns = map NonEmpty.toList . NonEmpty.groupBy (\a b -> distance a b < 8 * a.size)

-- | Whether there is a space between two turned glyphs.
isApart :: Glyph -> Glyph -> Bool
isApart a b = distance a b > a.advance + 0.15 * a.size

distance :: Glyph -> Glyph -> Double
distance a b = sqrt ((a.x - b.x) ^ (2 :: Int) + (a.y - b.y) ^ (2 :: Int))

-- | The glyphs without those that are drawn over their like, and those. A letter's double is off by less than a tenth of an em, and no letter is that narrow.
withoutShadows :: [Glyph] -> ([Glyph], [Glyph])
withoutShadows some = List.partition ((`Set.notMember` shadows) . (.order)) some
  where
    shadows = Set.fromList (concatMap (over [] . List.sortOn (.x)) (Map.elems (Map.fromListWith (<>) [(g.unicode, [g]) | g <- reverse some])))
    over _ [] = []
    over kept (g : more)
        | any (\k -> distance k g < 0.1 * g.size) (takeWhile (\k -> g.x - k.x < 0.1 * g.size) kept) = g.order : over kept more
        | otherwise = over (g : kept) more

-- | Glyphs that follow each other at one height, with no more than a space between them, which is 0.5 em at most.
runsOf :: [Glyph] -> [[Glyph]]
runsOf = map NonEmpty.toList . foldr add []
  where
    add g = \case
        run@(next :| _) : more | g.level, next.level, abs (g.y - next.y) < 0.1 * g.size, let gap = next.x - g.x - g.advance, gap > -g.size, gap < 0.6 * g.size -> NonEmpty.cons g run : more
        runs -> (g :| []) : runs

-- | What tells a line at the top or the bottom of a page from others, if it is one: which end, and its text without numbers. It needs how high the page's highest line begins and its lowest one ends.
atEdge :: Edges -> Line -> Maybe (Bool, Text)
atEdge edges l
    -- a table's rule may be the first or the last on a page
    | Bar <- (NonEmpty.head l.boxes).kind = Nothing
    | l.area.top > edges.highest = Just (True, key)
    | l.area.bottom < edges.lowest = Just (False, key)
    | otherwise = Nothing
  where
    key = Text.toLower (Text.filter isAlpha l.plain)

data Edges = Edges {highest, lowest :: Double}

edgesOf :: [Line] -> Edges
edgesOf ls = Edges{highest = maximum (0 : map (.area.bottom) ls), lowest = minimum (9999 : map (.area.top) ls)}

-- | The lines at the pages' ends that several pages have, but for their numbers.
runningOf :: [[Line]] -> Set (Bool, Text)
runningOf pages = Map.keysSet (Map.filter (> 1) (Map.fromListWith (+) [(key, 1 :: Int) | ls <- pages, key <- List.nub [k | l <- ls, Just k <- [atEdge (edgesOf ls) l]]]))
