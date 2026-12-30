-- | Prose set flush to both edges, except for the paragraph's last row. Rows break where they make the paragraph as a whole most even, as TeX's do, English words hyphenate where that helps, and URLs and paths break without hyphens, at their marks. Runs of spaces keep their width, and stretch as one gap.
module Hekhal.Internal.Layout.Justify (justify) where

import Data.Array (Array, listArray, (!))
import Data.Char (isAlpha, isAlphaNum, isLower, isUpper)
import Data.List (sort, sortOn, (!?))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Text.Hyphenation (english_US, hyphenate)

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text

import Hekhal.Cell (Cell (..), Layout, rowWidth)

-- | One line of text is one paragraph.
justify :: Layout
justify width line = setParagraph (max 1 width) (concatMap (uncurry3 pieces) (wordsOf line))
  where
    uncurry3 f (a, b, c) = f a b c

data Piece = Piece {pieceCells :: [Cell], boundary :: After}

data After = Space [Cell] | Join Double Hyphen

data Hyphen = Added | Own | Bare
    deriving (Eq)

data Fitness = VeryLoose | Loose | Decent
    deriving (Enum, Eq, Ord)

linePenalty
    , hyphenPenalty
    , slashPenalty
    , locatorPenalty
    , emergencyPenalty
    , doubleHyphenDemerits
    , finalHyphenDemerits
    , adjacentDemerits ::
        Double
linePenalty = 10
hyphenPenalty = 50
slashPenalty = 100
locatorPenalty = 300
emergencyPenalty = 1000
doubleHyphenDemerits = 10000
finalHyphenDemerits = 5000
adjacentDemerits = 10000

stretch :: Double
stretch = 0.5

wordsOf :: Text -> [(Int, Text, Int)]
wordsOf = trailing . leading . go 0
  where
    go start text
        | Text.null text = []
        | otherwise =
            let (word, rest) = Text.break (== ' ') text
                (gap, after) = Text.span (== ' ') rest
             in (start, word, Text.length gap) : go (start + Text.length word + Text.length gap) after
    leading ((start, "", gap) : (_, word, after) : rest) = (start, spaces gap <> word, after) : rest
    leading ((start, "", gap) : []) = [(start, spaces gap, 0)]
    leading ws = ws
    trailing ws = case reverse ws of
        (start, word, gap) : earlier -> reverse ((start, word <> spaces gap, 0) : earlier)
        [] -> [(0, "", 0)]
    spaces = (`Text.replicate` " ") . max 0

cellsFrom :: Int -> Text -> [Cell]
cellsFrom start text = [Cell c (Just k) | (k, c) <- zip [start ..] (Text.unpack text)]

pieces :: Int -> Text -> Int -> [Piece]
pieces start word gapLength = zipWith Piece (splitCells (map fst joins) (cellsFrom start word)) (map snd joins <> [Space gap])
  where
    gap = [Cell ' ' (Just k) | k <- [start + Text.length word .. start + Text.length word + gapLength - 1]]
    joins = case locator word of
        Just (lead, core) -> bare lead core
        Nothing -> sortOn fst (wordBreaks word)
    bare lead core = [(lead + k, Join cost Bare) | (k, cost) <- codeBreaks core]

wordBreaks :: Text -> [(Int, After)]
wordBreaks word =
    [(k, Join hyphenPenalty Own) | k <- explicit] <> [(k, Join hyphenPenalty Added) | k <- syllables]
  where
    chars = Text.unpack word
    hyphens = [k | (k, (a, '-', b)) <- zip [2 ..] (zip3 chars (drop 1 chars) (drop 2 chars)), isAlphaNum a, isAlphaNum b]
    dashes = [k | (k, c) <- zip [1 .. length chars - 1] chars, c `elem` ['—', '–']]
    explicit = sort (hyphens <> dashes)
    syllables =
        [ start + Text.length lead + k
        | (start, part) <- zip (0 : explicit) (splitText explicit word)
        , let (lead, rest) = Text.break isAlpha part
              (core, trail) = Text.span isAlpha rest
        , Text.all (not . isAlpha) trail
        , Text.all isLower (Text.drop 1 core)
        , let syllable = hyphenate english_US (Text.unpack core)
        , k <- scanl1 (+) (map length (zipWith const syllable (drop 1 syllable)))
        ]

locator :: Text -> Maybe (Int, Text)
locator word
    | "://" `Text.isInfixOf` core || Text.count "/" core >= 2 || Text.any (== '/') core && Text.any (== '.') core =
        Just (Text.length lead, core)
    | otherwise = Nothing
  where
    (lead, rest) = Text.span (`elem` ("([{<\"'‘“" :: String)) word
    core = Text.dropWhileEnd (`elem` (")]}>\"'’”.,;:!?" :: String)) rest

codeBreaks :: Text -> [(Int, Double)]
codeBreaks core =
    [ (k, cost)
    | (k, (twoBefore, before, after)) <- zip [1 ..] (zip3 (' ' : chars) chars (drop 1 chars))
    , Just cost <- [breakCost twoBefore before after]
    ]
  where
    chars = Text.unpack core
    breakCost twoBefore before after
        | twoBefore == '/' && before == '/' && isAlphaNum after = Just slashPenalty
        | isAlphaNum before && after == '/' = Just slashPenalty
        | before `elem` (":=&" :: String) && isAlphaNum after = Just locatorPenalty
        | isAlphaNum before && after `elem` ("~.,-_?#%=&" :: String) = Just locatorPenalty
        | isLower before && isUpper after = Just locatorPenalty
        | otherwise = Nothing

splitText :: [Int] -> Text -> [Text]
splitText offsets text =
    zipWith (\from to -> Text.take (to - from) (Text.drop from text)) (0 : offsets) (offsets <> [Text.length text])

splitCells :: [Int] -> [Cell] -> [[Cell]]
splitCells offsets cells = zipWith (\from to -> take (to - from) (drop from cells)) (0 : offsets) (offsets <> [length cells])

setParagraph :: Int -> [Piece] -> [[Cell]]
setParagraph width paragraph = zipWith3 setRow [0 :: Int ..] (0 : map (+ 1) ends) ends
  where
    ps = concatMap emergency paragraph
    emergency p
        | rowWidth (pieceCells p) + hyphenWidth p <= width = [p]
        | otherwise =
            zipWith Piece (map pure (pieceCells p)) (map (const (Join emergencyPenalty Bare)) (drop 1 (pieceCells p)) <> [boundary p])
    hyphenWidth p = case boundary p of
        Join _ Added -> 1
        _ -> 0
    n = length ps
    piece = listArray (0, n - 1) ps :: Array Int Piece
    widthBefore = listArray (0, n) (scanl (+) 0 (map (rowWidth . pieceCells) ps)) :: Array Int Int
    gapWidthBefore = listArray (0, n) (scanl (+) 0 [case boundary p of Space gap -> length gap; Join{} -> 0 | p <- ps]) :: Array Int Int
    gapsBefore = listArray (0, n) (scanl (+) 0 [case boundary p of Space _ -> 1; Join{} -> 0 | p <- ps]) :: Array Int Int
    final j = j == n - 1
    penalty j
        | final j = 0
        | otherwise = case boundary (piece ! j) of
            Join cost _ -> cost
            Space _ -> 0
    hyphenated j =
        not (final j) && case boundary (piece ! j) of
            Join _ hyphen -> hyphen == Added
            Space _ -> False
    flagged j =
        j >= 0 && not (final j) && case boundary (piece ! j) of
            Join _ hyphen -> hyphen /= Bare
            Space _ -> False
    measure i j =
        ( widthBefore ! (j + 1) - widthBefore ! i + gapWidthBefore ! j - gapWidthBefore ! i + fromEnum (hyphenated j)
        , gapsBefore ! j - gapsBefore ! i
        )
    row i j =
        let (natural, gaps) = measure i j
            slack = width - natural
            ratio = fromIntegral slack / (stretch * fromIntegral gaps) :: Double
            badness
                | slack < 0 || final j = 0
                | gaps == 0 = if slack == 0 then 0 else 10000
                | otherwise = min 10000 (100 * ratio ^ (3 :: Int))
            fitness
                | slack <= 0 || final j = Decent
                | gaps == 0 || ratio > 1 = VeryLoose
                | ratio > 0.5 = Loose
                | otherwise = Decent
            demerits =
                (linePenalty + badness) ^ (2 :: Int)
                    + penalty j ^ (2 :: Int)
                    + (if flagged j && flagged (i - 1) then doubleHyphenDemerits else 0)
                    + (if final j && flagged (i - 1) then finalHyphenDemerits else 0)
                    + (if slack < 0 then 1e9 * fromIntegral (negate slack) else 0)
         in ( fitness
            , \previous -> demerits + if abs (fromEnum fitness - fromEnum previous) > 1 then adjacentDemerits else 0
            )
    best = listArray (-1, n - 1) (map breakAfter [-1 .. n - 1]) :: Array Int (Map Fitness (Double, Int, Fitness))
    breakAfter (-1) = Map.singleton Decent (0, -1, Decent)
    breakAfter j =
        Map.fromListWith
            min
            [ (fitness, (total + demerits previous, i - 1, previous))
            | i <- j : takeWhile (\i -> fst (measure i j) <= width) [j - 1, j - 2 .. 0]
            , let (fitness, demerits) = row i j
            , (previous, (total, _, _)) <- Map.toList (best ! (i - 1))
            ]
    ends = reverse (chain (n - 1) (minimum (best ! (n - 1))))
    chain j (_, before, fitness)
        | before < 0 = [j]
        | otherwise = j : chain before (best ! before Map.! fitness)
    setRow index i j =
        let (natural, gaps) = measure i j
            ws = wordsIn [piece ! k | k <- [i .. j]]
            extras
                | final j || natural >= width || gaps == 0 = replicate gaps 0
                | otherwise = spread index (map (endsSentence . fst) (init ws)) (width - natural)
            widen (_, gap) extra = gap <> [Cell ' ' Nothing | _ <- [1 .. extra]]
            hyphen = [Cell '-' Nothing | hyphenated j]
         in concat (zipWith (<>) (map fst ws) (zipWith widen ws extras <> [hyphen]))
    wordsIn [] = []
    wordsIn (p : rest) = case boundary p of
        Space gap -> (pieceCells p, gap) : wordsIn rest
        Join{} -> case wordsIn rest of
            (w, gap) : more -> (pieceCells p <> w, gap) : more
            [] -> [(pieceCells p, [])]
    endsSentence cells =
        case dropWhile ((`elem` (")]\"'”’" :: String)) . (.character)) (reverse cells) of
            c : _ -> c.character `elem` (".!?:;" :: String)
            [] -> False

spread :: Int -> [Bool] -> Int -> [Int]
spread index stops slack = [base + fromEnum (k `elem` chosen) | k <- [0 .. gaps - 1]]
  where
    gaps = length stops
    (base, left) = slack `divMod` gaps
    ordered = if odd index then reverse else id
    atStops = take left (ordered [k | (k, True) <- zip [0 ..] stops])
    others = ordered [k | (k, False) <- zip [0 ..] stops]
    remaining = left - length atStops
    chosen = atStops <> mapMaybe (others !?) [(2 * m + 1) * length others `div` (2 * remaining) | m <- [0 .. remaining - 1]]
