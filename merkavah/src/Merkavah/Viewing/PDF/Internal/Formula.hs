{-# LANGUAGE StrictData #-}

-- | A row of boxes as LaTeX: which of them stand on its baseline, and which are the scripts and limits of those.
module Merkavah.Viewing.PDF.Internal.Formula (Frame (..), Atom (..), Script (..), atoms, row, compound, wrong, latexOf, rowsOf, onLine, frameOf, tally, frameFrom, atomArea, boxesOf, isDigits, operators) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isMark)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Box
import Merkavah.Viewing.PDF.Internal.LaTeX (accents)
import Merkavah.Viewing.PDF.Internal.LaTeX qualified as LaTeX
import Merkavah.Viewing.PDF.Internal.Symbols (Style (..))
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), hull)

-- | What stands on the baseline, with what is attached to it. The scripts are in the order in which they are written.
data Atom = Atom {nucleus :: Box, scripts :: [(Script, Box)]}

data Script = Before Bool | Superscript | Subscript | Over | Under
    deriving stock (Eq, Show)

-- | The baseline and the size of a row.
data Frame = Frame {base, size :: Double}

atomArea :: Atom -> Area
atomArea atom = hull (atom.nucleus.area :| map ((.area) . snd) atom.scripts)

-- | In the order in which TeX writes them.
boxesOf :: Atom -> [Box]
boxesOf atom = before <> [atom.nucleus] <> after
  where
    before = [b | (s, b) <- atom.scripts, early s]
    after = [b | (s, b) <- atom.scripts, not (early s)]
    early = \case Before _ -> True; Over -> True; _ -> False

frameOf :: NonEmpty Box -> Frame
frameOf = frameFrom . foldr1 (<>) . NonEmpty.map tally

-- | How many boxes there are of each base, size and kind, which are few in a line of many: with the base of the first.
data Tally = Tally Double (Map (Double, Placing, Double) Int)

-- | The size of a delimiter or an operator is that of its font, which has one size for all styles.
data Placing = Free | ByAxis | OnBase
    deriving stock (Eq, Ord)

instance Semigroup Tally where
    Tally first a <> Tally _ b = Tally first (Map.unionWith (+) a b)

tally :: Box -> Tally
tally b = Tally b.base (Map.singleton (b.base, placing, b.size) 1)
  where
    placing = case b.kind of
        Fence _ _ -> Free
        Operator _ -> Free
        Centred -> ByAxis
        -- so is that of a tick or a cross, which a font of ornaments may have larger than the text
        _ | Text.any (\c -> c >= '\x2700' && c <= '\x27bf') b.latex -> Free
        _ -> OnBase

frameFrom :: Tally -> Frame
frameFrom (Tally first counts) = Frame{base, size}
  where
    boxes = Map.toAscList counts
    sizes = [s | ((_, placing, s), _) <- boxes, placing /= Free]
    size = maximum (0.01 : if null sizes then [s | ((_, _, s), _) <- boxes] else sizes)
    mains = [box | box@((_, placing, s), _) <- boxes, placing == Free || s > 0.9 * size]
    certain = [box | box@((_, placing, _), _) <- mains, placing /= ByAxis]
    bases = [(b, n) | ((b, _, _), n) <- if null certain then mains else certain]
    base = case List.sortOn (negate . sum . map snd) (List.groupBy (\(a, _) (b, _) -> abs (a - b) < 0.05 * size) bases) of
        ((b, _) : _) : _ -> b
        _ -> first

-- | Whether the box stands on the baseline itself. Boxes that TeX aligns are off by no more than the file's rounding.
onLine :: Frame -> Box -> Bool
onLine frame box = case box.kind of
    Bar -> True
    -- its base is guessed by the size of its parts, and an axis is a quarter of it high
    Centred -> abs (box.base - frame.base) < 0.2 * frame.size
    -- they are centred on the axis of their style, which in a script is lower
    Fence _ _ -> abs (box.base - frame.base) < 0.12 * frame.size
    Operator _ -> abs (box.base - frame.base) < 0.12 * frame.size
    -- the sizes of scripts are at most 0.8 of their line's (8 pt at 10 pt), but those of footnotes and captions differ by 0.9
    -- small capitals may be capitals of a smaller size, which stand on the line itself, as no script does
    Word _ | box.size > 0.65 * frame.size, abs (box.base - frame.base) < 0.02 * frame.size -> True
    _ -> box.size > 0.85 * frame.size && abs (box.base - frame.base) < 0.08 * frame.size

atoms :: Frame -> [Box] -> [Atom]
atoms frame = attach [] [] . worded
  where
    -- the letters of a word are one box
    worded (b : more) | b' : rest <- more, isWordBox b, isWordBox b', b.kind == b'.kind, onLine frame b, onLine frame b', abs (b.base - b'.base) < 0.02 * b.size, sticks b b', isDigits b.latex == isDigits b'.latex || not (isMathematical b b') = worded (merged b b' : rest)
    worded (b : more) = b : worded more
    worded [] = []
    isMathematical b b' = not (isDigits b.latex && isWord b'.latex || isWord b.latex && isDigits b'.latex)
    isWordBox b = case b.kind of Word _ -> Text.all (\c -> isAlphaNum c || isMark c) b.latex; _ -> False
    -- the space between words is at least 0.22 em, that of cmr10 shrunk, and the widest kern 0.08
    sticks b b' = b'.area.left - b.area.right < 0.15 * b.size && b'.area.left - b.area.right > -0.15 * b.size
    merged b b' = b{area = hull (b.area :| [b'.area]), latex = b.latex <> b'.latex, marks = b.marks <> b'.marks, doubtful = b.doubtful || b'.doubtful}

    -- goes along the row with the atoms so far, the last first, and the boxes since that stand off the baseline
    attach done off (b : rest)
        | onLine frame b = let (done', before) = distribute done (Just b) (reverse off) in attach (Atom b before : done') [] rest
        | otherwise = attach done (b : off) rest
    attach done off [] = reverse (fst (distribute done Nothing (reverse off)))

    -- gives what stands between two atoms to either of them
    distribute done _ [] = (done, [])
    distribute done next (b : more) =
        let (part, rest) = scriptOf (b :| more)
            script = row part
            (done', before) = give done next script
            (done'', before') = distribute done' next rest
         in (done'', before <> before')
    give done next script
        | Just n <- next, centredOn script n = (done, [(Over, script)])
        | previous : earlier <- done, centredOn script previous.nucleus = (add Under script previous : earlier, [])
        | previous : operator : earlier <- done, Just both <- operatorOf operator previous, centredOn script both = (Atom both [(Under, script)] : earlier, [])
        | previous : earlier <- done, not (prescript previous next script), script.area.left < (atomArea previous).right + (if isOperator previous then 1 else 0.35) * frame.size || isNothing next = (add (sideOf script) script previous : earlier, [])
        | isJust next = (done, [(Before (raised script), script)])
        | otherwise = (Atom (emptyAt script) [(sideOf script, script)] : done, [])
    -- whether it belongs to what follows it: there is nothing before it, or it stands by the next and away from the last
    prescript previous next script = case next of
        Nothing -> False
        Just n -> opens previous || distance > 0.15 * frame.size && distance > n.area.left - script.area.right + 0.08 * frame.size && not (isOperator previous)
      where
        distance = script.area.left - (atomArea previous).right
    opens atom = null atom.scripts && case atom.nucleus.kind of Fence Opening _ -> True; _ -> False
    isOperator atom = case atom.nucleus.kind of Operator _ -> True; _ -> False
    add side script atom = case (List.unsnoc atom.scripts, if side == Under && raised script then Over else side) of
        -- the rows of \substack
        (Just (earlier, (Under, above)), Under) -> atom{scripts = earlier <> [(Under, row (above :| [script]))]}
        (_, side') -> atom{scripts = atom.scripts <> [(side', script)]}
    raised script = script.base > frame.base
    sideOf script = if raised script then Superscript else Subscript
    emptyAt script = Box{area = script.area{right = script.area.left}, base = frame.base, size = frame.size, kind = Compound, latex = "{}", marks = [], doubtful = True}
    -- limits are centred, and overlap what they belong to, which scripts never do: an operator's slant shifts them by at most half of its italic correction, 0.22 em
    centredOn script b = abs (middle script - middle b) < 0.25 * frame.size && script.area.left < b.area.right - 0.1 * frame.size && script.area.right > b.area.left + 0.1 * frame.size && (script.area.bottom > b.base + 0.3 * b.size || script.area.top < b.base + 0.1 * b.size)
    -- "lim sup" and "arg max" are two words over one limit
    operatorOf a b
        | null a.scripts, null b.scripts, isWord a.nucleus.latex, isWord b.nucleus.latex, b.nucleus.area.left - a.nucleus.area.right < 0.3 * frame.size = Just (merged a.nucleus b.nucleus){latex = a.nucleus.latex <> " " <> b.nucleus.latex}
        | otherwise = Nothing

-- | The boxes from the first on that are one script: a second one starts further left, and at another height.
scriptOf :: NonEmpty Box -> (NonEmpty Box, [Box])
scriptOf (first :| more) = go (tally first) first.area (first :| []) more
  where
    go counts area@Area{left, right} some (b : rest)
        -- what is over a prime is another script
        | all ((== "\\prime") . (.latex)) some, b.latex /= "\\prime", b.base > base + 0.1 * size = (NonEmpty.reverse some, b : rest)
        | (b.size > 0.85 * size && b.kind /= Centred || b.size > 1.1 * size), abs (b.base - base) > 0.15 * size || b.area.left < left - 0.1 * size, b.area.left < right - 0.2 * size || abs (b.base - base) > 0.5 * size = (NonEmpty.reverse some, b : rest)
        | otherwise = go (counts <> tally b) (hull (area :| [b.area])) (NonEmpty.cons b some) rest
      where
        Frame{base, size} = frameFrom counts
    go _ _ some [] = (NonEmpty.reverse some, [])

-- | The whole as one box.
row :: NonEmpty Box -> Box
row boxes = case rowsOf (NonEmpty.toList boxes) of
    rows@(_ : _ : _) -> (compound boxes ("\\begin{matrix}" <> Text.intercalate " \\\\ " (map (unwrapped . LaTeX.nested . (.latex)) rowed) <> "\\end{matrix}")){doubtful = any (.doubtful) rowed}
      where
        rowed = [row (r :| rs) | r : rs <- rows]
        -- some of the rows may be together already
        unwrapped latex = fromMaybe latex (Text.stripPrefix "\\begin{matrix}" latex >>= Text.stripSuffix "\\end{matrix}")
    _ | not (any (onLine frame) boxes) -> (compound boxes (LaTeX.join (map (.latex) (NonEmpty.toList boxes)))){doubtful = True}
    _ -> (compound boxes (latexOf frame some)){marks = concatMap (concatMap (.marks) . boxesOf) some, base = frame.base, size = frame.size, doubtful = any (.doubtful) boxes || any (wrong frame) some}
  where
    frame = frameOf boxes
    some = atoms frame (NonEmpty.toList boxes)

-- | Boxes as one, of which the LaTeX is known.
compound :: NonEmpty Box -> Text -> Box
compound boxes latex = Box{area = around boxes, base = frame.base, size = frame.size, kind = Compound, latex, marks = concatMap (.marks) boxes, doubtful = any (.doubtful) boxes}
  where
    frame = frameOf boxes

-- | Whether TeX can't have put the scripts there.
wrong :: Frame -> Atom -> Bool
wrong frame atom = any misplaced atom.scripts || atom.nucleus.kind `elem` [Accent, Unknown, Radical] || isPiece atom.nucleus.kind
  where
    isPiece = \case Piece _ -> True; _ -> False
    isClosing = \case Fence Closing _ -> True; _ -> False
    misplaced (side, script) = case side of
        -- what is before a letter, such as the index of a function, is short
        Before _ -> width script > 1.3 * frame.size || isClosing atom.nucleus.kind
        -- cmsy10 raises superscripts by at least 0.29, and more only over a nucleus that is high
        -- and nobody raises something to a bracket that opens or an equals sign
        Superscript -> atom.nucleus.latex `elem` ["=", "(", "["] || script.size > 0.9 * frame.size || script.base > max atom.nucleus.area.top (frame.base + 0.7 * frame.size) + 0.1 * frame.size
        Subscript -> script.size > 0.9 * frame.size || script.base < min atom.nucleus.area.bottom frame.base - 0.6 * frame.size
        _ -> False

latexOf :: Frame -> [Atom] -> Text
latexOf frame = LaTeX.join . spaced . texts
  where
    -- words with spaces between them are text
    texts [] = []
    texts (a : rest)
        | plainWord a, (more, others) <- span plainWord rest, let words' = a : more, length words' > 1, or (zipWith apart words' more) = (a, others, "\\text{ " <> sentence words' <> " }") : texts others
        | otherwise = (a, rest, render frame a) : texts rest
    plainWord a = null a.scripts && case a.nucleus.kind of Word style -> not style.italic && Text.any isAlpha a.nucleus.latex && a.nucleus.latex `Set.notMember` operators; _ -> False
    apart a b = gap a b > 0.2 * frame.size
    gap a b = (atomArea b).left - (atomArea a).right
    sentence (a : b : more) = LaTeX.plain a.nucleus.latex <> (if apart a b then " " else "") <> sentence (b : more)
    sentence as = Text.concat [LaTeX.plain a.nucleus.latex | a <- as]
    spaced = concat . (\some -> zipWith (\(a, _, latex) next -> [latex, maybe "" (\(n, _, _) -> if wide a n then " \\quad " else "") next]) some (map Just (drop 1 some) <> [Nothing]))
    -- the space of \quad is 1 em, and that of a relation 0.28
    wide a n = gap a n > 0.9 * frame.size

render :: Frame -> Atom -> Text
render frame atom = beside name after
  where
    box = atom.nucleus
    (before, after) = List.partition (\(side, _) -> case side of Before _ -> True; _ -> False) atom.scripts
    limited = [() | (side, _) <- after, side `elem` [Over, Under]]
    name =
        (if null before then "" else "{}" <> Text.concat [(if up then "^" else "_") <> group' b | (Before up, b) <- before]) <> case box.kind of
            Word style
                | not (null limited), Text.any isAlpha box.latex -> if box.latex `Set.member` withLimits then "\\" <> Text.filter isAlpha box.latex <> "\\limits" else "\\operatorname*{" <> Text.replace " " "\\," box.latex <> "}"
                | otherwise -> upright style box.latex
            Operator isLarge
                | null limited, isLarge, not (null after), not integral -> LaTeX.large box.latex <> "\\nolimits"
                | not (null limited), integral || not isLarge -> (if isLarge then LaTeX.large else id) box.latex <> "\\limits"
                | isLarge -> LaTeX.large box.latex
            Fence _ _ -> box.latex
            _ | Text.any (`elem` ("^_" :: String)) box.latex, not (null atom.scripts), box.kind == Compound -> "{" <> box.latex <> "}"
            _ -> box.latex
    integral = "int" `Text.isSuffixOf` box.latex
    takesLimits = case box.kind of Operator _ -> True; Word _ -> True; Compound -> "\\overbrace" `Text.isPrefixOf` box.latex || "\\underbrace" `Text.isPrefixOf` box.latex; _ -> False
    -- TeX writes the superscript before the subscript, unless they are scripts of different things
    beside latex = \case
        (Superscript, up) : (Subscript, down) : rest -> beside (latex <> "_" <> group' down <> raised up <> further rest) rest
        (Superscript, up) : rest -> beside (latex <> raised up <> further rest) rest
        (Subscript, down) : rest -> beside (latex <> "_" <> group' down <> further rest) rest
        (Over, up) : rest
            | takesLimits -> beside (latex <> "^" <> group' up) rest
            | otherwise -> beside ("\\overset" <> group' up <> "{" <> latex <> "}") rest
        (Under, down) : rest
            | takesLimits -> beside (latex <> "_" <> group' down) rest
            | otherwise -> beside ("\\underset" <> group' down <> "{" <> latex <> "}") rest
        (Before _, _) : rest -> beside latex rest
        [] -> latex
    further rest = if null rest then "" else "{}"
    raised up
        | not (Text.null up.latex), Text.replace "\\prime" "" up.latex == "" = Text.replicate (Text.count "\\prime" up.latex) "'"
        | otherwise = "^" <> group' up
    -- the first scripts have at least 0.6 of the size (8 pt at 12), and the scripts of those 0.5
    group' b = "{" <> (if b.size < 0.58 * frame.size && frame.size > 8 then "\\scriptscriptstyle " else "") <> LaTeX.script b.latex <> "}"

-- | Characters of a font for text in a formula.
upright :: Style -> Text -> Text
upright style latex
    | Just (letter, mark) <- Text.unsnoc latex, Text.length letter == 1, Just accent <- lookup mark accents = accent <> "{" <> upright style letter <> "}"
    | Text.any isMark latex = "\\text{" <> latex <> "}"
    | Text.all (not . isAlphaNum) latex = LaTeX.plain latex
    | Text.all isDigit latex, not style.bold = latex
    | latex `Set.member` operators, not style.bold, not style.italic, not style.sans, not style.typewriter = "\\" <> latex
    | style.bold && style.italic = "\\boldsymbol{" <> written <> "}"
    | style.bold = "\\mathbf{" <> written <> "}"
    | style.sans = "\\mathsf{" <> written <> "}"
    | style.typewriter = "\\mathtt{" <> written <> "}"
    | style.italic = if Text.length latex == 1 then latex else "\\mathit{" <> written <> "}"
    | otherwise = "\\mathrm{" <> written <> "}"
  where
    written = LaTeX.plain latex

isWord, isDigits :: Text -> Bool
isWord latex = not (Text.null latex) && Text.all (\c -> isAlpha c || isMark c) latex
isDigits latex = not (Text.null latex) && Text.all isDigit latex

operators, withLimits :: Set Text
operators = withLimits <> Set.fromList (Text.words "sin cos tan cot sec csc sinh cosh tanh coth arctan arcsin arccos log ln lg exp dim ker deg arg hom")
withLimits = Set.fromList (Text.words "lim sup inf max min det gcd Pr limsup liminf") <> Set.fromList ["lim sup", "lim inf"]

-- | The rows of boxes that stand below each other: each starts left of the end of the one above it, and at least 0.8 of a line lower.
rowsOf :: [Box] -> [[Box]]
rowsOf [] = []
rowsOf (first : more) = go (tally first) first.area (first :| []) more
  where
    Frame{size} = frameOf (first :| more)
    go counts area some (b : rest)
        | b.size > 0.85 * size, b.kind /= Bar, b.base < base - 0.8 * size, b.area.left < area.right - 0.2 * size, (_ : _) <- mains, b.area.top < minimum (base : map (.area.bottom) mains) + 0.1 * size = NonEmpty.toList (NonEmpty.reverse some) : go (tally b) b.area (b :| []) rest
        | otherwise = go (counts <> tally b) (hull (area :| [b.area])) (NonEmpty.cons b some) rest
      where
        frame@Frame{base} = frameFrom counts
        mains = [m | m <- NonEmpty.toList some, m.size > 0.85 * size, onLine frame m]
    go _ _ some [] = [NonEmpty.toList (NonEmpty.reverse some)]
