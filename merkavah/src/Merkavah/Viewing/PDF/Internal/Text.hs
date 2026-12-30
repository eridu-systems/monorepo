-- | Lines of text with formulas in them.
module Merkavah.Viewing.PDF.Internal.Text (Span (..), Look (..), Formula (..), spans, proseSpans, formulaOf, plainOf, plainNote, readable) where

import Data.Char (isAlpha, isAscii, isDigit, isMark)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Normalize (NormalizationMode (NFC, NFKC), normalize)
import Merkavah.Viewing.PDF.Internal.Box
import Merkavah.Viewing.PDF.Internal.Formula
import Merkavah.Viewing.PDF.Internal.LaTeX qualified as LaTeX
import Merkavah.Viewing.PDF.Internal.Symbols (Style (..))
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), hull)

-- | A part of a line, and whether there is a space before it.
data Span = Span {look :: Look, text :: Text, spaced :: Bool, marks :: [Int], area :: Area}
    deriving stock (Show)

data Look = Plain Style | Mathematics Formula | Note | Raised | Lowered
    deriving stock (Show)

-- | A formula, and whether TeX couldn't have made it as it is read.
data Formula = Formula {latex :: Text, isDisplay :: Bool, marks :: [Int], area :: Area, doubtful :: Bool}
    deriving stock (Show)

formulaOf :: Frame -> Bool -> NonEmpty Atom -> Formula
formulaOf frame isDisplay some =
    Formula
        { latex = (if isDisplay then LaTeX.displayed else LaTeX.inline) (latexOf frame (NonEmpty.toList some))
        , isDisplay
        , marks
        , area = hull (NonEmpty.map atomArea some)
        , doubtful = any (\a -> any (.doubtful) (boxesOf a) || wrong frame a) some || marks /= List.sort marks
        }
  where
    marks = concatMap (concatMap (.marks) . boxesOf) some

-- | A line as a reader sees it, without LaTeX.
plainOf :: [Atom] -> Text
plainOf some = Text.concat [(if maybe False (`apart` a) before then " " else "") <> readable a.nucleus.latex | (before, a) <- zip (Nothing : map Just some) some]

-- | Whether there is a space between two atoms: the narrowest of cmr10 is 0.22 em, that of others 0.13, and the widest kern 0.08.
apart :: Atom -> Atom -> Bool
apart a b = gap a b > 0.11 * min a.nucleus.size b.nucleus.size

gap :: Atom -> Atom -> Double
gap a b = (atomArea b).left - (atomArea a).right

-- | Characters of text, with ligatures as letters and accents on their letters.
readable :: Text -> Text
readable text
    | Text.all isAscii text = text
    | otherwise = (Text.replace "L\x335" "\x141" . Text.replace "l\x335" "\x142" . normalize NFC . dotted . Text.concatMap (\c -> if c >= '\xfb00' && c <= '\xfb06' then normalize NFKC (Text.singleton c) else Text.singleton c)) text

-- | An accent takes the place of a letter's dot, so TeX puts it on one without.
dotted :: Text -> Text
dotted text = case Text.breakOn "\x131" text of
    (before, rest) | Just (_, after) <- Text.uncons rest -> before <> (if maybe False (isMark . fst) (Text.uncons after) then "i" else "\x131") <> dotted after
    _ -> text

-- | The text of a line of prose, where what is raised after a word may be a note's number.
proseSpans :: [Atom] -> [Span]
proseSpans some = concat (zipWith piece (Nothing : map Just some) some)
  where
    piece before a =
        [script b side | (side, b) <- a.scripts, isBefore side]
            <> (Span{look = Plain (styleOf a), text = readable a.nucleus.latex, spaced = maybe False (`apart` a) before, marks = a.nucleus.marks, area = a.nucleus.area} : [script b side | (side, b) <- a.scripts, not (isBefore side)])
      where
        script b side
            -- words are no script, wherever they stand
            | Text.length (Text.filter isAlpha t) > 5 = made (Plain (styleOf a)) t True
            | otherwise = made (lookOf side t) (Text.filter (/= ' ') t) False
          where
            t = unwrapped b.latex
            made look text spaced = Span{look, text, spaced, marks = b.marks, area = b.area}
        lookOf side t
            | side `elem` [Superscript, Before True, Over], Text.all (\c -> isDigit c || c `elem` (",*\x2020\x2021" :: String)) t, not (endsWithDigit a.nucleus.latex) = Note
            | side `elem` [Superscript, Before True, Over] = Raised
            | otherwise = Lowered
    -- the words of a script without the LaTeX that says their font
    unwrapped = readable . Text.filter (`notElem` ("{}\\" :: String)) . (\t -> foldl' (\done command -> Text.replace command "" done) t ["\\mathrm", "\\mathbf", "\\mathit", "\\mathsf", "\\mathtt", "\\boldsymbol", "\\text", "\\scriptscriptstyle", "\\scriptstyle", "\\textstyle"])
    isBefore = \case Before _ -> True; Over -> True; _ -> False
    endsWithDigit t = maybe False (isDigit . snd) (Text.unsnoc t)

spans :: Frame -> [Atom] -> [Span]
spans frame some = go Nothing (List.groupBy (\a b -> fst a == fst b) (zip (mathematical frame some) some))
  where
    go _ [] = []
    go before (run : rest) = made <> go (latest before (map snd run)) rest
      where
        made
            | any fst run, (lead, core, trail) <- trimmed (map snd run) = texts before lead <> maybe [] (pure . mathematics (latest before lead)) (NonEmpty.nonEmpty core) <> texts (latest before (lead <> core)) trail
            | otherwise = texts before (map snd run)
    latest = foldl' (\_ a -> Just a)
    trimmed as = let (lead, rest) = if startsNumber as then ([], as) else List.span stop as; trail = List.takeWhile stop (reverse rest) in (lead, take (length rest - length trail) rest, reverse trail)
    stop a = null a.scripts && isText a && a.nucleus.latex `elem` [",", ".", ";", ":"]
    -- a number such as .5
    startsNumber = \case
        a : b : _ -> a.nucleus.latex == "." && Text.all isDigit (Text.take 1 b.nucleus.latex) && gap a b < 0.1 * frame.size
        _ -> False
    mathematics before core = let formula = formulaOf frame False core in Span{look = Mathematics formula, text = "$" <> formula.latex <> "$", spaced = maybe False (`apart` NonEmpty.head core) before, marks = formula.marks, area = formula.area}
    texts before as = concat (zipWith piece (before : map Just as) as)
    piece before a = [note b | (Before _, b) <- a.scripts] <> (Span{look = Plain (styleOf a), text = readable a.nucleus.latex, spaced = maybe False (`apart` a) before, marks = a.nucleus.marks, area = a.nucleus.area} : [note b | (side, b) <- a.scripts, side `notElem` [Before True, Before False]])
    note b = Span{look = Note, text = plainNote b.latex, spaced = False, marks = b.marks, area = b.area}

styleOf :: Atom -> Style
styleOf a = case a.nucleus.kind of Word style -> style; _ -> Style{bold = False, italic = False, sans = False, smallCaps = False, typewriter = False}

-- | The LaTeX of a note's mark as text.
plainNote :: Text -> Text
plainNote = Text.filter (/= ' ') . replaced
  where
    replaced t = foldl' (\done (from, to) -> Text.replace from to done) t [("\\ast", "*"), ("\\star", "*"), ("\\dagger", "\x2020"), ("\\ddagger", "\x2021"), ("\\text{\xa7}", "\xa7"), ("\\text{\xb6}", "\xb6"), ("\\text{\x2013}", "\x2013"), ("\\text{\x2020}", "\x2020"), ("\\text{\x2021}", "\x2021"), ("\\text{--}", "\x2013"), ("\\mathrm{", ""), ("\\mathit{", ""), ("}", "")]

isText :: Atom -> Bool
isText a = case a.nucleus.kind of Word _ -> True; _ -> False

-- | Which atoms of a line belong to formulas: those of the fonts of mathematics, and the digits, signs and brackets of a font for text around them.
mathematical :: Frame -> [Atom] -> [Bool]
mathematical frame some = settled (zipWith3 (\before a after -> certain a || isVariable before a after) (Nothing : map Just some) some (map Just (drop 1 some) <> [Nothing]))
  where
    settled now = let next = bracketed (zipWith3 decide (Nothing : map Just pairs) pairs (map Just (drop 1 pairs) <> [Nothing])); pairs = zip now some in if next == now then now else settled next
    certain a
        -- the brackets and signs of cmr10 are also those of text
        | not (isText a) = not (null a.scripts) || Text.length a.nucleus.latex > 1 || not (Text.all (`elem` ("()[]:;!" :: String)) a.nucleus.latex) || isItalic a
        | null a.scripts = a.nucleus.latex == "="
        | otherwise = not (isNote a)
    -- an italic letter among upright words is a variable, where a font has both the letters of text and of mathematics
    isVariable before a after = slanted a && Text.length a.nucleus.latex == 1 && Text.all isAlpha a.nucleus.latex && not (any (maybe False slanted) [before, after]) && any (maybe False (\n -> isText n && Text.length n.nucleus.latex > 1)) [before, after]
    slanted a = case a.nucleus.kind of Word style -> style.italic && not style.bold; _ -> False
    isItalic a = case a.nucleus.kind of Sign _ -> Text.all isAlpha a.nucleus.latex; _ -> False
    -- raised digits after a word or a stop are a note, and after a number or a single letter an exponent
    isNote a = beginsText a || all (\(side, b) -> side `elem` [Superscript, Before True] && isLabel (plainNote b.latex)) a.scripts && not (Text.all isDigit a.nucleus.latex) && (Text.length a.nucleus.latex > 1 || not (Text.any isAlpha a.nucleus.latex))
    -- the words that are one letter, after a footnote's number. Iodine has isotopes too, of three digits.
    beginsText a = isText a && a.nucleus.latex `elem` ["A", "I"] && not (null a.scripts) && all (\(side, b) -> side == Before True && Text.length (plainNote b.latex) < 3 && Text.all isDigit (plainNote b.latex)) a.scripts
    -- a list of numbers, or a sign or a letter by itself
    isLabel t = Text.all (\c -> isDigit c || c `elem` (",\x2013" :: String)) t || Text.length t == 1 || Text.all (\c -> Text.length t < 12 && (isAlpha c && Text.count "," t > 0 || isDigit c || c `elem` (",*\x2020\x2021\xa7" :: String))) t
    decide before (isMathematics, a) after
        | isMathematics = True
        | not (null a.scripts) = False
        | t `elem` ["+", "/", "<", ">"] = linked 0.6 before || linked 0.6 after
        -- TeX puts 0.17 em after a comma in a formula, and at least 0.22 after one in text
        | t `elem` [",", ";", ":"] = linked 0.1 before && linked 0.2 after || t == ":" && linked 0.6 before && linked 0.3 after
        | t == "." = linked 0.05 before && linked 0.05 after || signed before && maybe False (\(_, n) -> isDigits (Text.take 1 n.nucleus.latex) && gap a n < 0.1 * frame.size) after
        | t `Set.member` operators = linked 0.6 after
        | t == "!" = linked 0.05 before
        | isDigits t || Text.length t == 1 && Text.all isAlpha t = linked 0.1 before || linked 0.1 after || signed before || signed after
        | otherwise = False
      where
        t = a.nucleus.latex
        linked most = maybe False (\(is, n) -> is && distance n < most * frame.size)
        signed = maybe False (\(is, n) -> is && distance n < 0.6 * frame.size && n.nucleus.latex `Set.member` signs)
        distance n = max (gap a n) (gap n a)
    -- brackets with nothing but mathematics between them
    bracketed now = [is || any (\(open, close) -> i == open || i == close || i > open && i < close) pairs | (i, is) <- zip [0 ..] now]
      where
        pairs = [(open, close) | (open, close, inner) <- matched [] (zip3 [0 :: Int ..] now some), not (null inner), any fst inner || attached open, all (\(is, a) -> is || quiet a.nucleus.latex) inner]
        attached open = or [is && gap a b < 0.1 * frame.size | (i, is, a, b) <- List.zip4 [1 ..] now some (drop 1 some), i == open]
    quiet t = t `elem` [",", ";", "=", "+", "/", ".", ":", "-"] || isDigits t || Text.length t == 1 && Text.all isAlpha t
    -- each closing bracket with the one that it closes, and what is between them
    matched open = \case
        (i, is, a) : rest
            | t `elem` ["(", "["] -> matched ((i, []) : inside) rest
            | t `elem` [")", "]"], (start, inner) : outer <- open -> (start, i, inner) : matched [(s, (is, a) : inner <> within) | (s, within) <- outer] rest
            | otherwise -> matched inside rest
          where
            t = if null a.scripts || t' `elem` [")", "]"] then t' else ""
            t' = a.nucleus.latex
            inside = [(s, (is, a) : within) | (s, within) <- open]
        [] -> []
    signs = Set.fromList ["=", "+", "-", "<", ">", "/", "\\to", "\\le", "\\ge", "\\leqslant", "\\geqslant", "\\in", "\\equiv", "\\sim", "\\approx", "\\pm", "\\cdot", "\\times", "\\ne", "\\ll", "\\gg", "\\subset", "\\subseteq", "\\simeq", "\\cong"]
