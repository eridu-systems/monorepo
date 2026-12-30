-- | What TeX makes of several glyphs or with rules, put together again: each pass takes the boxes in the order in which TeX wrote them, and replaces neighbours by one box.
module Merkavah.Viewing.PDF.Internal.Passes (assembled) where

import Data.Char (isAlpha)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Box
import Merkavah.Viewing.PDF.Internal.Formula (compound, row, rowsOf)
import Merkavah.Viewing.PDF.Internal.LaTeX qualified as LaTeX
import Merkavah.Viewing.PDF.Internal.Symbols (Joined (..), Tall (..))
import Merkavah.Viewing.PDF.Internal.Symbols qualified as Symbols
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), hull)

-- | All the passes. What is inside of something has to be found before it.
assembled :: [Box] -> [Box]
assembled = tables . limits . ruled . accented . braced . negated . joined . extended . stacked

-- | Tall delimiters and radicals from their pieces, which stand above each other.
stacked :: [Box] -> [Box]
stacked (b : rest)
    | Piece origin <- b.kind
    , (more, others) <- List.span (belongs origin b) rest
    , Just tall <- Symbols.piecesOf origin.font [o.name | Piece o <- map (.kind) (b : more)] =
        let ys = map (.base) (b : more)
            area = (around (b :| more)){top = maximum ys + tall.above * b.size, bottom = minimum ys - tall.below * b.size}
            (part, delimiter) = unsized tall.delimiter
         in b{area, base = (area.top + area.bottom) / 2 - axisHeight * b.size, kind = Fence part delimiter, latex = sizeFor ((area.top - area.bottom) / b.size) <> (case part of Opening -> "l"; Closing -> "r"; Neither -> "") <> delimiter, marks = concatMap (.marks) (b : more)} : stacked others
    | Radical <- b.kind, (more@(_ : _), others) <- List.span (\o -> o.kind == Radical && abs (o.area.left - b.area.left) < 0.1 * b.size) rest = (compound (b :| more) ""){kind = Radical} : stacked others
    | otherwise = b : stacked rest
  where
    belongs origin first other = case other.kind of
        Piece o -> o.font == origin.font && abs (o.x - origin.x) < 0.1 * first.size
        _ -> False
stacked [] = []

-- | The command for the size of a delimiter that is so many ems high: those of cmex10 are 1.2, 1.8, 2.4 and 3.
sizeFor :: Double -> Text
sizeFor high
    | high < 1.5 = "\\big"
    | high < 2.1 = "\\Big"
    | high < 2.7 = "\\bigg"
    | otherwise = "\\Bigg"

-- | Arrows of any length, which are a relation's bars and its head, each over the end of the last. TeX makes \\longrightarrow of two.
extended :: [Box] -> [Box]
extended (b : rest)
    | (more@(_ : _), others) <- run b rest, any isHead (b : more), Just command <- arrow (map (.latex) (b : more)) = (compound (b :| more) command){base = b.base, kind = b.kind} : extended others
    | otherwise = b : extended rest
  where
    run before (o : more) | isPart before, isPart o, o.area.left < before.area.right - 0.02 * b.size, o.area.right > before.area.right, abs (o.base - b.base) < 0.02 * b.size = let (some, others) = run o more in (o : some, others)
    run _ others = ([], others)
    isPart o = o.latex `elem` ["-", "="] || isHead o
    isHead o = o.latex `elem` ["\\to", "\\leftarrow", "\\Rightarrow", "\\Leftarrow"]
    arrow parts = case (take 1 parts, take 1 (reverse parts)) of
        (["-"], ["\\to"]) -> Just "\\longrightarrow"
        (["\\leftarrow"], ["-"]) -> Just "\\longleftarrow"
        (["="], ["\\Rightarrow"]) -> Just "\\Longrightarrow"
        (["\\Leftarrow"], ["="]) -> Just "\\Longleftarrow"
        (["\\leftarrow"], ["\\to"]) -> Just "\\longleftrightarrow"
        (["\\Leftarrow"], ["\\Rightarrow"]) -> Just "\\Longleftrightarrow"
        _ -> Nothing
extended [] = []

-- | Commands that are several glyphs, such as long arrows, which have relations' bars and heads that overlap.
joined :: [Box] -> [Box]
joined (b : rest)
    | Just (command, firstRise, parts, others) <- longest = (compound (b :| parts) command){base = originOf b - firstRise * b.size, kind = case b.kind of { Word _ -> Compound; k -> k }} : joined others
    | otherwise = b : joined rest
  where
    longest = case List.sortBy (comparing (\(_, _, parts, _) -> negate (length parts))) [found | first <- keyOf b, j <- Map.findWithDefault [] first joinedByFirst, Just found <- [match j]] of
        found : _ -> Just found
        [] -> Nothing
    match j = case j.parts of
        (_, _, _, rise) : more | (parts, others) <- splitAt (length more) rest, length parts == length more, and (zipWith (fits rise) more parts) -> Just (j.command, rise, parts, others)
        _ -> Nothing
    fits rise (font, name, x, y) part = (font, name) `elem` keyOf part && abs (part.area.left - b.area.left - x * b.size) < 0.06 * b.size && abs (originOf part - originOf b - (y - rise) * b.size) < 0.06 * b.size
    originOf box = case box.kind of Sign o -> o.y; _ -> box.base
joined [] = []

keyOf :: Box -> [(Text, Text)]
keyOf box = case box.kind of
    Sign o -> [(o.font, o.name)]
    Piece o -> [(o.font, o.name)]
    -- the dots of \\vdots are those of any text
    Word _ | box.latex == "." -> [dot]
    _ -> []

dot :: (Text, Text)
dot = ("", "period")

joinedByFirst :: Map (Text, Text) [Joined]
joinedByFirst = Map.fromListWith (<>) [((font, name), [j{parts}]) | j <- Symbols.joined, parts@((font, name, _, _) : _) <- [map anyDot j.parts], j.command `notElem` ["\\ldots", "\\dots"]]
  where
    anyDot (font, name, x, y) = if name == "period" then (fst dot, name, x, y) else (font, name, x, y)

-- | The slash of \not, which has no width, and the arrows of any length.
negated :: [Box] -> [Box]
negated (b : other : rest)
    -- \slashed puts a / over the middle of what follows
    | b.latex `elem` ["/", "\\not"], b.latex == "\\not" || abs (middle other - middle b) < 0.15 * other.size, abs (other.area.left - b.area.left) < other.size = (compound (b :| [other]) (case other.latex of "=" -> "\\ne"; "\\in" -> "\\notin"; latex -> "\\not" <> latex)){base = other.base, kind = case other.kind of { Word _ -> Compound; k -> k }} : negated rest
negated (b : rest) = b : negated rest
negated [] = []

-- | Braces above and below, of which TeX makes an operator that has the text by them as its limit.
braced :: [Box] -> [Box]
braced = go []
  where
    go done (b : rest)
        | Piece origin <- b.kind
        , (more, others) <- List.span (\o -> o.kind == Bar || isPiece o && abs (o.base - origin.y) < 0.1 * b.size) rest
        , pieces <- b : more
        , length (filter isPiece pieces) == 4
        , Area{left, right} <- around (b :| more) =
            let inside o = middle o > left - 0.1 * b.size && middle o < right + 0.1 * b.size && o.kind /= Bar
                (above, before) = List.span (\o -> inside o && o.base > origin.y) done
                (below, after) = List.span (\o -> inside o && o.base < origin.y) others
             in case (NonEmpty.nonEmpty (reverse above), NonEmpty.nonEmpty below) of
                    -- the label below a brace is smaller than what is above it, and drawn later
                    (Just content, _) | maximum (map (.size) above) >= maximum (0 : map (.size) below) -> go ((brace "\\underbrace" pieces content True) : before) others
                    (_, Just content) -> go ((brace "\\overbrace" pieces content False) : done) after
                    _ -> go (b : done) rest
        | otherwise = go (b : done) rest
    go done [] = reverse done
    isPiece o = case o.kind of Piece _ -> True; _ -> False
    brace command pieces content contentFirst =
        let whole = row content
         in (compound (whole :| pieces) (command <> "{" <> LaTeX.nested whole.latex <> "}")){base = whole.base, size = whole.size, marks = if contentFirst then whole.marks <> concatMap (.marks) pieces else concatMap (.marks) pieces <> whole.marks, doubtful = whole.doubtful}

-- | Accents, which TeX writes before what they are on.
accented :: [Box] -> [Box]
accented (a : rest)
    | a.kind == Accent
    , (content@(first : _), others) <- under rest
    , all (\b -> b.area.left < a.area.right + a.size && b.area.right > a.area.left - a.size && abs (b.base - a.base) < 1.2 * a.size) content =
        let whole = row (first :| drop 1 content)
            marks = a.marks <> whole.marks
         in case (content, first.kind) of
                ([_], Word _) | Just mark <- combining a.latex -> accented (first{latex = Text.take 1 first.latex <> mark <> Text.drop 1 first.latex, marks} : others)
                _ -> accented (whole{latex = a.latex <> "{" <> LaTeX.nested whole.latex <> "}", marks, kind = Compound} : others)
    | otherwise = a : accented rest
  where
    -- as many of the next as it takes for the accent to be over their middle; a letter's slant shifts it by up to 0.2 em
    under boxes = case List.find (\(content, _) -> covered content) (map (`splitAt` boxes) [1 .. min 40 (length boxes)]) of
        Just found -> found
        Nothing -> splitAt 1 boxes
    covered = \case
        [] -> False
        b : bs -> let area = around (b :| bs) in (area.left + area.right) / 2 > middle a - 0.22 * a.size && area.right > a.area.right - 0.3 * a.size
    combining command = listToMaybe [Text.singleton mark | (mark, c) <- LaTeX.accents, c == command]
accented [] = []

-- | What TeX makes with a rule: fractions, radicals, and lines above and below. The shorter rules are inside of the longer.
ruled :: [Box] -> [Box]
ruled boxes = foldl' (flip one) boxes (map (.marks) (List.sortOn width (filter ((== Bar) . (.kind)) boxes)))
  where
    one mark some = case List.break ((== mark) . (.marks)) some of
        (before, bar : after) | Just (earlier, new, later) <- withRule (reverse before) bar after -> reverse earlier <> (new : later)
        _ -> some

-- | Boxes that are taken in one after the other: the area of all, the largest size, and the heights and widths that they cover, in order and without overlaps.
data Grown = Grown {whole :: Area, most :: Double, heights, widths :: [(Double, Double)]}

-- | What each of the boxes makes with those before it.
growing :: [Box] -> [Grown]
growing = \case
    [] -> []
    first : more -> scanl (\grown b -> Grown{whole = hull (grown.whole :| [b.area]), most = max grown.most b.size, heights = cover (heightOf b) grown.heights, widths = cover (widthOf b) grown.widths}) Grown{whole = first.area, most = first.size, heights = [heightOf first], widths = [widthOf first]} more
  where
    heightOf b = (b.area.bottom, b.area.top)
    widthOf b = (b.area.left, b.area.right)
    cover (low, high) = \case
        [] -> [(low, high)]
        (start, end) : others
            | high < start -> (low, high) : (start, end) : others
            | end < low -> (start, end) : cover (low, high) others
            | otherwise -> cover (min low start, max high end) others

-- | What a rule makes of its neighbours, those before it, the nearest first, and those after it: what is left of both, and the new box between them.
withRule :: [Box] -> Box -> [Box] -> Maybe ([Box], Box, [Box])
withRule before bar after
    | radical : earlier <- before
    , radical.kind == Radical
    , abs (radical.area.right - bar.area.left) < 0.15 * radical.size =
        let (inside, later) = List.span (\b -> within b && b.base < bar.base) after
            (index, others) = List.span (\b -> b.kind /= Bar && b.size < 0.6 * radical.size && b.area.right > radical.area.left + 0.2 * radical.size && b.base > radical.area.bottom) earlier
            degree = maybe "" (\some -> "[" <> LaTeX.nested (row some).latex <> "]") (NonEmpty.nonEmpty (reverse index))
         in case NonEmpty.nonEmpty inside of
                Just content -> let whole = row content in Just (others, (around' (reverse index <> [radical, bar] <> inside) whole){latex = "\\sqrt" <> degree <> "{" <> LaTeX.nested whole.latex <> "}", marks = concatMap (.marks) (reverse index) <> radical.marks <> bar.marks <> whole.marks, kind = Compound}, later)
                Nothing -> Nothing
    | Just above <- NonEmpty.nonEmpty (reverse numerator), Just below <- NonEmpty.nonEmpty denominator, fills [around above, around below] = Just (drop (length numerator) before, quotient (row above) (row below), drop (length denominator) after)
    | Just below <- NonEmpty.nonEmpty denominator, fills [around below], bar.base - (around below).top < 0.4 * sizeOf below, whole <- row below, isFormula whole = Just (before, (around' (bar : denominator) whole){latex = "\\overline{" <> LaTeX.nested whole.latex <> "}", marks = bar.marks <> whole.marks, kind = Compound}, drop (length denominator) after)
    | Just above <- NonEmpty.nonEmpty (reverse numerator), fills [around above], (around above).bottom - bar.base < 0.4 * sizeOf above, not (isText above), whole <- row above, isFormula whole = Just (drop (length numerator) before, (around' (numerator <> [bar]) whole){latex = "\\underline{" <> LaTeX.nested whole.latex <> "}", marks = whole.marks <> bar.marks, kind = Compound}, after)
    | otherwise = Nothing
  where
    within b = b.area.left > bar.area.left - 0.15 * b.size && b.area.right < bar.area.right + 0.25 * b.size
    numerator = near before (\b -> b.base > bar.base - 0.1 * b.size) (\area -> area.bottom - bar.base)
    denominator = near after (\b -> b.base < bar.base) (\area -> bar.base - area.top)
    -- the most of those next to the rule that are one piece, which is at the rule: a numerator without descenders in a display is 0.43 em over it, and a denominator without ascenders 0.51 em below
    near boxes side distance = case [n | (n, grown) <- reverse (zip [1 ..] (growing (takeWhile (\b -> b.kind /= Bar && within b && side b) boxes))), distance grown.whole < 0.6 * grown.most, not (apart (0.4 * grown.most) grown.heights), not (apart (1.1 * grown.most) grown.widths)] of
        n : _ -> take n boxes
        [] -> []
    -- the cells of a table are further apart than the parts of a formula
    apart most spans = or (zipWith (\(_, end) (start, _) -> start >= end + most) spans (drop 1 spans))
    sizeOf = maximum . NonEmpty.map (.size)
    -- TeX makes the rule as wide as the wider part and centres the other, and a table's rules are wider than what is in its cells
    fills areas = and [abs ((a.left + a.right) / 2 - middle bar) < 0.3 * unit | a <- areas] && maximum [a.right - a.left | a <- areas] > width bar - 0.45 * unit
    unit = maximum (1 : map (.size) (numerator <> denominator))
    isText = all (\b -> case b.kind of Word _ -> True; _ -> False)
    -- the rules between the rows of a table are no lines over a formula
    isFormula whole = letters whole < 5 && not (any (`Text.isInfixOf` whole.latex) ["\\begin{matrix}", "\\text{ "])
    letters whole = length [() | b <- numerator <> denominator, any (`elem` whole.marks) b.marks, Word _ <- [b.kind], Text.all isAlpha b.latex]
    around' boxes whole = case NonEmpty.nonEmpty boxes of Just some -> whole{area = around some}; Nothing -> whole
    quotient above below =
        let part = max above.size below.size
            -- by cmsy10's font dimensions 8 and 9 a numerator is 0.68 em over the baseline in displays, where its parts have the formula's size, and 0.39 em else, where they have 0.7 of it. One that is deep is so high that it doesn't touch the rule.
            isDisplay = abs (raised - expected 0.427 0.12) < abs (raised - expected 0.206 0.06)
            raised = (above.base - bar.base) / part
            expected shift clearance = max shift ((above.base - above.area.bottom) / part + clearance)
            size = if isDisplay then part else part / 0.7
         in Box{area = (around' [above, bar, below] bar).area, base = bar.base - axisHeight * size, size, kind = Centred, latex = LaTeX.fraction isDisplay above.latex below.latex, marks = above.marks <> bar.marks <> below.marks, doubtful = above.doubtful || below.doubtful}

-- | Big operators with their limits: one is written before the operator and one after it, and TeX centres them.
limits :: [Box] -> [Box]
limits = go []
  where
    go done (b : rest)
        | isOperator b
        , (over, before) <- List.span (small b (\s -> s.area.bottom > b.area.top - 0.1 * b.size)) done
        , (below, after) <- List.span (small b (\s -> s.area.top < b.area.bottom + 0.1 * b.size)) rest
        , overs <- centred b (reverse over)
        , unders <- centred b below
        , not (null overs && null unders)
        , whole <- row (b :| []) =
            let up = row <$> NonEmpty.nonEmpty overs
                down = row <$> NonEmpty.nonEmpty unders
                some = foldr (:) [b] (maybe [] pure up) <> maybe [] pure down
                part sign = maybe "" (\script -> sign <> "{" <> LaTeX.script script.latex <> "}")
             in go ((whole{area = around (b :| some), base = b.base, kind = case b.kind of { Operator isLarge -> Operator isLarge; k -> k }, latex = named b <> part "_" down <> part "^" up, marks = concatMap (.marks) some, doubtful = any (.doubtful) some} : (if null overs then over <> before else before))) (if null unders then below <> after else after)
        | otherwise = go (b : done) rest
    go done [] = reverse done
    isOperator b = case b.kind of Operator _ -> True; Compound -> any (`Text.isPrefixOf` b.latex) ["\\overbrace", "\\underbrace"]; _ -> False
    named b = case b.kind of
        Operator isLarge -> (if isLarge then LaTeX.large else id) b.latex <> (if not isLarge || "int" `Text.isSuffixOf` b.latex then "\\limits" else "")
        _ -> b.latex
    small b side s = s.size < 0.85 * b.size && s.kind /= Bar && not (isOperator s && s.size > 0.85 * b.size) && side s && abs (middle s - middle b) < 12 * b.size && abs (s.base - b.base) < 3 * b.size
    centred b some = case NonEmpty.nonEmpty some of
        -- an integral's italic correction is 0.44 em, by half of which its limits are shifted
        Just s | area <- around s, abs ((area.left + area.right) / 2 - middle b) < 0.3 * b.size, area.left < b.area.right - 0.1 * b.size, area.right > b.area.left + 0.1 * b.size -> some
        _ -> []

-- | Matrices and cases: rows beside a tall delimiter.
tables :: [Box] -> [Box]
tables (b : rest)
    | Fence part delimiter <- b.kind
    , part /= Closing
    , (inside, after) <- List.break (closes b) (takeLevel b rest)
    , inner <- tables inside
    , rows@(_ : _ : _) <- rowsOf inner
    , -- the scripts of a delimiter are smaller
      part == Opening || maximum (map (.size) inside) > 0.85 * b.size
    , all (not . null) rows =
        let closing = take 1 after
            others = drop (length inside + length closing) rest
            columns = columnsOf (map cellsOf rows)
            written = Text.intercalate " \\\\ " (map (Text.intercalate " & " . map (maybe "" (LaTeX.nested . (.latex)))) columns)
            marks = b.marks <> concatMap (concatMap (maybe [] (.marks))) columns <> concatMap (.marks) closing
            pair = (delimiter, [d | Fence _ d <- map (.kind) closing])
            environment name = "\\begin{" <> name <> "}" <> written <> "\\end{" <> name <> "}"
            latex = case pair of
                ("(", [")"])
                    | [[Just n], [Just k]] <- columns, n.base - k.base > 1.3 * n.size || n.size < 0.85 * b.size -> "\\binom{" <> LaTeX.nested n.latex <> "}{" <> LaTeX.nested k.latex <> "}"
                    | otherwise -> environment "pmatrix"
                ("[", ["]"]) -> environment "bmatrix"
                ("|", ["|"]) -> environment "vmatrix"
                ("\\|", ["\\|"]) -> environment "Vmatrix"
                ("\\{", ["\\}"]) -> environment "Bmatrix"
                ("\\{", []) -> environment "cases"
                (_, other) -> "\\left" <> delimiter <> environment "matrix" <> "\\right" <> Text.concat (if null other then ["."] else other)
         in b{area = around (b :| inside <> closing), kind = Centred, size = maximum (map (.size) inside), base = (b.area.top + b.area.bottom) / 2 - axisHeight * maximum (map (.size) inside), latex, marks, doubtful = any (any (maybe False (.doubtful))) columns || null closing && delimiter `elem` ["(", "["]} : tables others
  where
    takeLevel d = beforeMiddle d [] . takeRows d.area.top . List.takeWhile (\o -> o.area.top < d.area.top + 0.35 * d.size && o.area.bottom > d.area.bottom - 0.35 * d.size && o.area.left > d.area.left)
    -- what is right of the rows and higher than the last of them comes after them
    takeRows _ [] = []
    takeRows low (o : more)
        | o.kind `elem` [Centred, Bar] || isFence o = o : takeRows low more
        | o.base > low + 0.35 * o.size, all (\later -> later.area.left > o.area.left - o.size) more, isWordy o = []
        | otherwise = o : takeRows (if isWordy o then o.base else low) more
    -- what follows rows on the level of the delimiter, on which none of them is, is on the line itself
    beforeMiddle d bases = \case
        o : more
            | stands o, not (closes d o), abs (o.base - d.base) < 0.05 * o.size, length bases > 1, all (\base -> abs (base - d.base) > 0.3 * o.size) bases -> []
            | otherwise -> o : beforeMiddle d (if stands o && all (\base -> abs (base - o.base) > 0.3 * o.size) bases then o.base : bases else bases) more
        [] -> []
    stands o = case o.kind of Word _ -> o.size > 0.85 * b.size; Sign _ -> o.size > 0.85 * b.size; Fence _ _ -> True; _ -> False
    isWordy o = case o.kind of Word _ -> True; _ -> False
    isFence o = case o.kind of Fence _ _ -> True; _ -> False
    closes d o = case o.kind of Fence p _ -> p /= Opening && abs (o.area.top - d.area.top) < 0.2 * d.size && abs (o.area.bottom - d.area.bottom) < 0.2 * d.size; _ -> False
tables (b : rest) = b : tables rest
tables [] = []

-- | The cells of a row: \arraycolsep twice is 1 em, and so is the \quad of cases.
cellsOf :: [Box] -> [Box]
cellsOf [] = []
cellsOf (first : more) = go (first :| []) more
  where
    go some (b : rest)
        | b.area.left - (around some).right > 0.8 * maximum (NonEmpty.map (.size) some) = row (NonEmpty.reverse some) : go (b :| []) rest
        | otherwise = go (NonEmpty.cons b some) rest
    go some [] = [row (NonEmpty.reverse some)]

-- | Each row with a cell in each column, by where the cells are.
columnsOf :: [[Box]] -> [[Maybe Box]]
columnsOf rows = [[List.find (overlaps column) cells | column <- columns] | cells <- rows]
  where
    overlaps (left, right) cell = cell.area.left < right && cell.area.right > left
    columns = foldl' add [] (List.sort [(cell.area.left, cell.area.right) | cell <- concat rows])
    add [] c = [c]
    add done (left, right) = case List.unsnoc done of
        Just (earlier, (l, r)) | left < r -> earlier <> [(l, max r right)]
        _ -> done <> [(left, right)]
