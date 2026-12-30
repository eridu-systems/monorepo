-- | A line of styled text as rows in a width. A line that is set flush is so to both edges, except for its last row and those whose spaces would more than double, and breaks where that makes it the most even as a whole, as TeX does: its English words hyphenate where that helps. Code keeps its spaces as they are, and breaks at them or else after its punctuation. URLs and paths break without hyphens, at their marks.
module Hekhal.Internal.Layout.Paragraph (
    Span (..),
    Setting (..),
    Row (..),
    set,
    naturalWidth,
) where

import Data.Array (Array, listArray, (!))
import Data.Array.Unboxed (UArray)
import Data.Array.Unboxed qualified as Unboxed
import Data.Char (isAlpha, isAlphaNum, isLower, isPunctuation, isSymbol, isUpper)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Internal.Shape (Fonts, Glyph (..), bearings, offsets, shape)
import Hekhal.Scene (Face (..), Lead, Run (..), Style (..))
import Text.Hyphenation (english_US, hyphenate)

-- | Text in one style, with no line breaks in it, and what a click on it does, if anything.
data Span = Span {style :: Style, text :: Text, lead :: Maybe Lead}
    deriving (Eq, Show)

-- | A line that is cut has one row: what doesn't fit is left out for "…".
data Setting = Flush | Ragged | Cut
    deriving (Eq, Show)

-- | A row, and the first character of the line that is in it. Its text is the line's from there to where the next row begins, and a soft hyphen after it if it ends in a hyphen that the line doesn't have. It extends to the end of its last word.
data Row = Row {from :: Int, extent :: Double, runs :: [Run]}
    deriving (Eq, Show)

-- | How wide a line is on one row.
naturalWidth :: Fonts -> [Span] -> Double
naturalWidth fonts = sum . map (last . placesOf fonts)

placesOf :: Fonts -> Span -> [Double]
placesOf fonts Span{style, text} = offsets fonts style.size style text

-- | The part of its ink by which a character hangs out of an edge, more if there is little of it at its side.
out :: Char -> Double
out character
    | character `elem` (".,“”‘’\"'" :: String) = 0.4
    | character `elem` ("-;:" :: String) = 0.3
    | character `elem` ("–—TY" :: String) = 0.1
    | character `elem` ("AVWvwy" :: String) = 0.06
    | otherwise = 0

-- | How much of a character is blank before its ink and after it, and how wide its ink is.
data Edges = Edges {before :: Double, after :: Double, ink :: Double}

edgesOf :: Fonts -> Style -> Char -> Edges
edgesOf fonts style character = case shape fonts style.size style (Text.singleton character) of
    [] -> Edges 0 0 0
    glyphs@(first : _) ->
        let (before, _) = bearings fonts style.size first
            (_, after) = bearings fonts style.size (last glyphs)
         in Edges{before, after, ink = max 0 (sum (map (.advance) glyphs) - before - after)}

-- | A stretch of a line that isn't broken, from a character to before another, and what follows it.
data Piece = Piece {start :: Int, end :: Int, boundary :: Boundary}

-- | Spaces, up to before a character, or a place where the line may break at a cost.
data Boundary = Gap Int | Join Double Hyphen

data Hyphen = Added | Own | Bare
    deriving (Eq)

data Fitness = Tight | Decent | Loose | VeryLoose
    deriving (Enum, Eq, Ord)

linePenalty, hyphenPenalty, slashPenalty, locatorPenalty, codePenalty, emergencyPenalty, doubleHyphenDemerits, finalHyphenDemerits, adjacentDemerits :: Double
linePenalty = 10
hyphenPenalty = 50
slashPenalty = 100
locatorPenalty = 300
codePenalty = 1400
emergencyPenalty = 2000
doubleHyphenDemerits = 10000
finalHyphenDemerits = 5000
adjacentDemerits = 10000

-- | The parts of its width that a space stretches and shrinks by at a badness of 100. It shrinks no further.
stretch, shrink :: Double
stretch = 0.6
shrink = 0.2

-- | The part of its width that a space stretches by at most. A row that needs more stays ragged.
most :: Double
most = 1

-- | The part of the width that a ragged row may fall short by at a badness of 100.
raggedness :: Double
raggedness = 0.3

-- | At least one row. So that an edge of prose looks straight, it is the ink of its letters that is at it, and punctuation hangs partly out of it, as pdfTeX's microtype has it.
set :: Fonts -> Setting -> Double -> [Span] -> [Row]
set fonts setting width spans
    | setting == Cut = set fonts Ragged (1 / 0) (cutTo fonts width spans)
    | Text.null whole = [Row 0 0 []]
    | otherwise = zipWith row (0 : map (+ 1) ends) ends
  where
    whole = foldMap (.text) spans
    size = Text.length whole
    spanEnds = drop 1 (scanl (+) 0 (map (Text.length . (.text)) spans))
    -- how far each character begins from the line's left edge, were it all on one row
    place = (placed Unboxed.!)
    placed = Unboxed.listArray (0, size) (concat (zipWith (\left -> map (+ left) . init) lefts each) <> [last lefts]) :: UArray Int Double
    each = map (placesOf fonts) spans
    lefts = scanl (+) 0 (map last each)

    pieces = listArray (0, count - 1) cut :: Array Int Piece
    cut = concatMap broken (if place unbroken.end <= width then [unbroken] else piecesOf setting isCode whole)
    -- where all of it fits on a row, no other rows are better
    unbroken = Piece 0 (if Text.all (== ' ') whole then size else Text.length (Text.dropWhileEnd (== ' ') whole)) (Gap size)
    count = length cut
    -- a piece that is too wide breaks anywhere, but not within a letter and its accents
    broken piece
        | advance <= width || advance - blank <= width = [piece]
        | otherwise =
            let cuts = [at | at <- [piece.start + 1 .. piece.end - 1], place at > place (at - 1)]
             in zipWith3 Piece (piece.start : cuts) (cuts <> [piece.end]) (map (const (Join emergencyPenalty Bare)) cuts <> [piece.boundary])
      where
        advance = place piece.end - place piece.start + hyphenOf piece
        -- what 'natural' leaves out at the edges
        blank = blankAt (.before) piece.start + (if hyphenOf piece > 0 then 0 else blankAt (.after) (piece.end - 1))
        blankAt side at = let style = styleBefore (at + 1) in if setting == Flush || style.face == Prose then side (edgesOf fonts style (characters Unboxed.! at)) else 0
    hyphenOf piece = case piece.boundary of
        Join _ Added -> Map.findWithDefault 0 (styleBefore piece.end) hyphens
        _ -> 0
    hyphens = Map.fromList [(span'.style, naturalWidth fonts [Span span'.style "-" Nothing]) | span' <- spans]
    styleBefore at = head' [span'.style | (span', end) <- zip spans spanEnds, at <= end]
    head' = foldr const (error "a character is in a span")

    hyphenBy = Unboxed.listArray (0, count - 1) (map hyphenOf cut) :: UArray Int Double
    gapsBefore = Unboxed.listArray (0, count) (scanl (+) 0 [if isJust (stretching piece) then 1 else 0 | piece <- cut]) :: UArray Int Int
    spaceBefore = Unboxed.listArray (0, count) (scanl (+) 0 [maybe 0 (\next -> place next - place piece.end) (stretching piece) | piece <- cut]) :: UArray Int Double
    isCode at = (styleBefore (at + 1)).face == Code
    -- where the space after a piece ends, if it is one that stretches
    stretching piece = case piece.boundary of
        Gap next | next > piece.end, not (isCode piece.end) -> Just next
        _ -> Nothing
    final j = j == count - 1
    natural i j = place (pieces ! j).end - place (pieces ! i).start + (if final j then 0 else hyphenBy Unboxed.! j) - outLeft i - outRight j
    outLeft i = hangingLeft Unboxed.! i
    outRight j = (if final j then blankRight else hangingRight) Unboxed.! j
    hangingLeft = Unboxed.listArray (0, count - 1) [(\(character, edges) -> edges.before + out character * edges.ink) (edgesAt piece.start) | piece <- cut] :: UArray Int Double
    hangingRight = Unboxed.listArray (0, count - 1) [(\(character, edges) -> edges.after + out character * edges.ink) (if hyphenOf piece > 0 then edgesFor (styleBefore piece.end) '-' else edgesAt (piece.end - 1)) | piece <- cut] :: UArray Int Double
    blankRight = Unboxed.listArray (0, count - 1) [(snd (edgesAt (piece.end - 1))).after | piece <- cut] :: UArray Int Double
    -- code is on a grid of its own, so its characters stay where they are
    edgesAt at
        | at >= 0, at < size, style <- styleBefore (at + 1), setting == Flush || style.face == Prose = edgesFor style (characters Unboxed.! at)
        | otherwise = (' ', Edges 0 0 0)
    edgesFor style character = (character, Map.findWithDefault (edgesOf fonts style character) (style, character) known)
    known = Map.fromList [((style, character), edgesOf fonts style character) | piece <- cut, at <- [piece.start, piece.end - 1], at >= 0, at < size, let (style, character) = (styleBefore (at + 1), characters Unboxed.! at)]
    characters = Unboxed.listArray (0, size - 1) (Text.unpack whole) :: UArray Int Char
    gaps i j = gapsBefore Unboxed.! j - gapsBefore Unboxed.! i
    space i j = spaceBefore Unboxed.! j - spaceBefore Unboxed.! i
    slackOf i j = width - natural i j
    reachesEdge i j = setting == Flush && slackOf i j < most * space i j
    smallest i j = natural i j - (if setting == Flush then shrink * space i j else 0)
    penalty j
        | final j = 0
        | Join cost _ <- (pieces ! j).boundary = cost
        | otherwise = 0
    flagged j
        | j >= 0, not (final j), Join _ hyphen <- (pieces ! j).boundary = hyphen /= Bare
        | otherwise = False

    fit i j = (fitness, \previous -> demerits + if abs (fromEnum fitness - fromEnum previous) > 1 then adjacentDemerits else 0)
      where
        slack = slackOf i j
        short = slack / (raggedness * width)
        ratio
            | final j && slack >= 0 = 0
            | setting == Ragged = short
            | reachesEdge i j = slack / ((if slack < 0 then shrink else stretch) * space i j)
            | otherwise = most / stretch + short
        fitness
            | ratio < -0.5 = Tight
            | ratio <= 0.5 = Decent
            | ratio <= 1 = Loose
            | otherwise = VeryLoose
        demerits =
            (linePenalty + min 10000 (100 * abs ratio ^ (3 :: Int))) ^ (2 :: Int)
                + penalty j ^ (2 :: Int)
                + (if flagged j && flagged (i - 1) then doubleHyphenDemerits else 0)
                + (if final j && flagged (i - 1) then finalHyphenDemerits else 0)
                + 1e9 * max 0 (smallest i j - width)
    best = listArray (-1, count - 1) (map breakAfter [-1 .. count - 1]) :: Array Int (Map Fitness (Double, Int, Fitness))
    breakAfter (-1) = Map.singleton Decent (0, -1, Decent)
    breakAfter j =
        Map.fromListWith
            min
            [ (fitness, (total + demerits previous, i - 1, previous))
            | i <- j : takeWhile (\i -> smallest i j <= width) [j - 1, j - 2 .. 0]
            , let (fitness, demerits) = fit i j
            , (previous, (total, _, _)) <- Map.toList (best ! (i - 1))
            ]
    ends = reverse (chain (count - 1) (minimum (best ! (count - 1))))
    chain j (_, before, fitness)
        | before < 0 = [j]
        | otherwise = j : chain before (best ! before Map.! fitness)

    row i j = Row{from, extent = natural i j + extra * fromIntegral (gaps i j), runs = zipWith hyphenated [length runs, length runs - 1 ..] runs}
      where
        from = (pieces ! i).start
        next = case (pieces ! j).boundary of
            _ | final j -> size
            Gap to -> to
            Join _ _ -> (pieces ! j).end
        slack = slackOf i j
        extra
            | gaps i j == 0 || not (reachesEdge i j) || final j && slack >= 0 = 0
            | otherwise = max (-shrink * space i j) slack / fromIntegral (gaps i j)
        -- each word with the space after it, or all of them where no space is widened
        starts = if extra == 0 then [] else [to | at <- [i .. j - 1], Just to <- [stretching (pieces ! at)]]
        runs = concat (zipWith3 stretchOf [0 :: Int ..] (from : starts) (starts <> [next]))
        stretchOf index one other =
            [ Run{left = place first - place from - outLeft i + extra * fromIntegral index, style = span'.style, text = Text.take (last' - first) (Text.drop (first - begin) span'.text), lead = span'.lead}
            | (span', begin, end) <- zip3 spans (0 : spanEnds) spanEnds
            , let first = max one begin
            , let last' = min other end
            , first < last'
            ]
        hyphenated left run
            | left == 1, not (final j), Join _ Added <- (pieces ! j).boundary = Run run.left run.style (run.text <> "\xAD") run.lead
            | otherwise = run

-- | As much of a line as fits, with "…" after it if that isn't all.
cutTo :: Fonts -> Double -> [Span] -> [Span]
cutTo fonts width spans
    | naturalWidth fonts spans <= width = spans
    | otherwise = fromMaybe [] (listToMaybe (dropWhile ((> width) . naturalWidth fonts) (map shortenedTo [size - 1, size - 2 .. 0])))
  where
    size = sum (map (Text.length . (.text)) spans)
    shortenedTo = shortest spans
    shortest those count = case those of
        first : rest@(_ : _) | count > Text.length first.text -> first : shortest rest (count - Text.length first.text)
        Span{style, text, lead} : _ -> [Span style (Text.stripEnd (Text.take count text) <> "…") lead]
        [] -> []

-- | The words of a line, broken where they may be, which text that isn't set flush has no hyphens for. Spaces at the start are part of the first word.
piecesOf :: Setting -> (Int -> Bool) -> Text -> [Piece]
piecesOf setting isCode line = go 0 (Text.length (Text.takeWhile (== ' ') line)) line
  where
    go start indent text
        | Text.null text = []
        | otherwise =
            let word = Text.takeWhile (/= ' ') (Text.drop indent text)
                end = start + indent + Text.length word
                rest = Text.drop (indent + Text.length word) text
                next = end + Text.length (Text.takeWhile (== ' ') rest)
                joins = [(start + indent + at, join) | (at, join) <- maybe (if any isCode [start + indent .. end - 1] then codeBreaks word else wordBreaks setting word) locatorBreaksIn (locator word)]
             in zipWith3 Piece (start : map fst joins) (map fst joins <> [end]) (map snd joins <> [Gap next]) <> go next 0 (Text.drop (next - end) rest)
    locatorBreaksIn (lead, core) = [(lead + at, Join cost Bare) | (at, cost) <- locatorBreaks core]

wordBreaks :: Setting -> Text -> [(Int, Boundary)]
wordBreaks setting word = sortOn fst ([(at, Join hyphenPenalty Own) | at <- explicit] <> [(at, Join hyphenPenalty Added) | setting == Flush, at <- syllables])
  where
    characters = Text.unpack word
    hyphens = [at | (at, (a, '-', b)) <- zip [2 ..] (zip3 characters (drop 1 characters) (drop 2 characters)), isAlphaNum a, isAlphaNum b]
    dashes = [at | (at, c) <- zip [1 .. length characters - 1] characters, c `elem` ['—', '–']]
    explicit = sort (hyphens <> dashes)
    syllables =
        [ start + Text.length lead + at
        | (start, part) <- zip (0 : explicit) (parts explicit word)
        , let (lead, rest) = Text.break isAlpha part
              (core, trail) = Text.span isAlpha rest
        , Text.all (not . isAlpha) trail
        , Text.all isLower (Text.drop 1 core)
        , let syllable = hyphenate english_US (Text.unpack core)
        , at <- scanl1 (+) (map length (zipWith const syllable (drop 1 syllable)))
        ]
    parts ats text = zipWith (\one other -> Text.take (other - one) (Text.drop one text)) (0 : ats) (ats <> [Text.length text])

-- | A URL or a path without the punctuation around it, and how much of that is before it.
locator :: Text -> Maybe (Int, Text)
locator word
    | "://" `Text.isInfixOf` core || Text.count "/" core >= 2 || Text.any (== '/') core && Text.any (== '.') core = Just (Text.length lead, core)
    | otherwise = Nothing
  where
    (lead, rest) = Text.span (`elem` ("([{<\"'‘“" :: String)) word
    core = Text.dropWhileEnd (`elem` (")]}>\"'’”.,;:!?" :: String)) rest

-- | After its punctuation, if letters are on both sides.
codeBreaks :: Text -> [(Int, Boundary)]
codeBreaks word = [(at, Join codePenalty Bare) | (at, before, after) <- zip3 [lead + 1 ..] characters (drop 1 characters), isMark before, isAlphaNum after]
  where
    lead = Text.length (Text.takeWhile (not . isAlphaNum) word)
    characters = drop lead (Text.unpack word)
    isMark character = (isPunctuation character || isSymbol character) && character `notElem` ("([{<\"'" :: String)

locatorBreaks :: Text -> [(Int, Double)]
locatorBreaks core = [(at, cost) | (at, (twoBefore, before, after)) <- zip [1 ..] (zip3 (' ' : characters) characters (drop 1 characters)), cost <- maybeToList (costOf twoBefore before after)]
  where
    characters = Text.unpack core
    costOf twoBefore before after
        | twoBefore == '/' && before == '/' && isAlphaNum after = Just slashPenalty
        | isAlphaNum before && after == '/' = Just slashPenalty
        | before `elem` (":=&" :: String) && isAlphaNum after = Just locatorPenalty
        | isAlphaNum before && after `elem` ("~.,-_?#%=&" :: String) = Just locatorPenalty
        | isLower before && isUpper after = Just locatorPenalty
        | otherwise = Nothing
