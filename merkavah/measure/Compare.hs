-- | Whether a formula, typeset again, has the glyphs that it was read from, arranged as they are.
module Compare (Difference, compared, unlike) where

import Data.Char (isAlpha, isAlphaNum, isDigit)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Symbols (Meaning (..), Role (..), Style (..), Tall (..))
import Merkavah.Viewing.PDF.Internal.Symbols qualified as Symbols
import Merkavah.Viewing.PDF.Internal.Text (Formula (..))
import Merkavah.Viewing.PDF.Internal.Trace (Glyph (..), Page (..), Rule (..))
import Typeset (Typeset (..), typeset)

-- | What of each formula of a trace's pages is different when TeX typesets it.
compared :: [Page] -> [Formula] -> IO [Maybe Difference]
compared pages formulas = zipWith (\f -> either (Just . Untypeset) (\t -> difference (readFrom f) (t.page.glyphs, t.page.rules))) formulas <$> typeset preamble [if f.isDisplay then "$\\displaystyle " <> f.latex <> "$" else "$" <> f.latex <> "$" | f <- formulas]
  where
    glyphs = Map.fromList [(g.order, g) | p <- pages, g <- p.glyphs]
    rules = Map.fromList [(r.order, r) | p <- pages, r <- p.rules]
    -- with the rules that the formula's file has among its glyphs and the formula doesn't
    readFrom f = case NonEmpty.nonEmpty [g | o <- f.marks, Just g <- [Map.lookup o glyphs]] of
        Nothing -> ([], [])
        Just some ->
            let own = [r | o <- f.marks, Just r <- [Map.lookup o rules]]
                between = Map.elems (fst (Map.split (maximum f.marks) (snd (Map.split (minimum f.marks) rules))))
                inside r = r.left > minimum (fmap (.x) some) - 2 && r.right < maximum (fmap (\g -> g.x + g.advance) some) + 2
             in (NonEmpty.toList some, own <> [r | r <- between, r.order `notElem` f.marks, inside r])

preamble :: Text
preamble = "\\documentclass{article}\\usepackage[T1]{fontenc}\\usepackage{mathtools,amssymb,mathrsfs,dsfont,stmaryrd}\\DeclareFontFamily{T1}{cmr}{}\\DeclareUnicodeCharacter{2019}{'}\\DeclareUnicodeCharacter{FFFD}{?}\\DeclareUnicodeCharacter{231F}{.}\\let\\ordinarybb\\mathbb\\renewcommand\\mathbb[1]{\\ifnum9<1#1 \\mathds{#1}\\else\\ordinarybb{#1}\\fi}"

data Difference = Untypeset Text | Glyphs [Text] [Text] | Arrangement Text
    deriving stock (Show)

unlike :: Difference -> Text
unlike = \case
    Untypeset why -> why
    Glyphs a b -> "glyphs: " <> Text.unwords a <> " -> " <> Text.unwords b
    Arrangement why -> "arrangement: " <> why

data Item = Item {what :: Text, x, end, y, size :: Double, order :: Int, fixed :: Bool}

-- | The difference between what was read and what it became.
difference :: ([Glyph], [Rule]) -> ([Glyph], [Rule]) -> Maybe Difference
difference read' made
    | whats a /= whats b = Just (Glyphs (whats a) (whats b))
    | otherwise = Arrangement <$> arrangement (scaled a) (scaled b)
  where
    (a, b) = (itemsOf read', itemsOf made)
    whats = map (.what)

scaled :: [Item] -> [Item]
scaled items = [i{x = i.x / main, end = i.end / main, y = i.y / main, size = i.size / main} | i <- items]
  where
    main = maximum (1 : [i.size | i <- items, i.fixed])

itemsOf :: ([Glyph], [Rule]) -> [Item]
itemsOf (glyphs, rules) = pieced (List.sortOn (.order) (concatMap ofGlyph glyphs <> map ofRule rules))
  where
    ofRule r = Item{what = "rule", x = r.left, end = r.right, y = r.y, size = 1, order = r.order, fixed = False}
    ofGlyph g =
        let font = Symbols.fontOf g.font
         in case Symbols.meaning font g of
                Nothing -> [one ("?" <> g.name) False]
                Just m -> case m.role of
                    Letter style -> [(one (styled style c) True){x = g.x + share * n, end = g.x + share * (n + 1)} | let text = Text.filter (/= ' ') (Text.concatMap plainly m.latex), let share = g.advance / fromIntegral (max 1 (Text.length text)), (n, c) <- zip [0 ..] (Text.chunksOf 1 text)]
                    Fence -> [one (unsized m.latex) False]
                    Operator -> [one m.latex False]
                    Piece -> [one ("piece:" <> font.family <> ":" <> g.name) False]
                    Radical -> [one "radical" False]
                    _ | several@(_ : _ : _) <- parts (same m.latex) -> [one what False | what <- several]
                    _ -> [one (same m.latex) (same m.latex `notElem` ["\\not", "\\sim", "="])]
      where
        one what fixed = Item{what, x = g.x, end = g.x + g.advance, y = g.y, size = g.size, order = g.order, fixed}
    unsized latex = same (foldr (\size rest -> maybe rest id (Text.stripPrefix size latex)) latex ["\\bigg", "\\Bigg", "\\big", "\\Big"])
    styled s c
        | not alphanumeric = same c
        | s.bold && s.italic = "\\boldsymbol{" <> c <> "}"
        | s.bold = "bold " <> c
        | s.sans, not digit = "sans " <> c
        | s.typewriter, not digit = "typewriter " <> c
        | s.italic = c
        | Text.any isAlpha c = "upright " <> c
        | otherwise = c
      where
        alphanumeric = Text.all isAlphaNum c
        digit = Text.all isDigit c

-- | Commands that are one glyph in some fonts, and several in Computer Modern.
parts :: Text -> [Text]
parts = \case
    "\\bowtie" -> ["\\triangleright", "\\triangleleft"]
    "\\cong" -> ["\\sim", "="]
    "\\models" -> ["|", "="]
    "\\doteq" -> [".", "="]
    "\\ne" -> ["\\not", "="]
    "\\notin" -> ["\\not", "\\in"]
    other -> [other]

-- | One name for what looks the same.
same :: Text -> Text
same = \case
    "\\lbrace" -> "\\{"
    "\\rbrace" -> "\\}"
    "\\mid" -> "|"
    "\\Box" -> "\\square"
    "\\vert" -> "|"
    "\\parallel" -> "\\|"
    "\\Vert" -> "\\|"
    "\\smallsetminus" -> "\\setminus"
    "\\backslash" -> "\\setminus"
    "\\bigtriangleup" -> "\\triangle"
    "/" -> "\\not"
    "\\leqslant" -> "\\le"
    "\\geqslant" -> "\\ge"
    "\\mathds{1}" -> "\\mathbb{1}"
    "\\mathbbm{1}" -> "\\mathbb{1}"
    other
        | Just rest <- Text.stripPrefix "\\mathds" other -> "\\mathbb" <> rest
        | Just rest <- Text.stripPrefix "\\mathbbm" other -> "\\mathbb" <> rest
        | Just rest <- Text.stripPrefix "\\wide" other -> "\\" <> rest
    other -> other

plainly :: Char -> Text
plainly = \case
    '\xfb00' -> "ff"
    '\xfb01' -> "fi"
    '\xfb02' -> "fl"
    '\xfb03' -> "ffi"
    '\xfb04' -> "ffl"
    '\x2019' -> "'"
    c -> Text.singleton c

-- | The pieces of one delimiter as the delimiter, whose size is TeX's choice, and those of one radical as one.
pieced :: [Item] -> [Item]
pieced (i : rest)
    | Just (font, _) <- piece i =
        let (more, others) = List.span (\o -> (fst <$> piece o) == Just font && abs (o.x - i.x) < 0.5 * i.size) rest
         in i{what = maybe "?" (same . (.delimiter)) (Symbols.piecesOf font (map snd (concatMap (maybe [] pure . piece) (i : more))))} : pieced others
    | i.what == "radical" = i : pieced (dropWhile (\o -> o.what == "radical" && abs (o.x - i.x) < 1) rest)
    -- an arrow may have any number of bars
    | o : others <- rest, i.what `elem` ["-", "="], o.what == i.what, o.x < i.end - 0.02 * i.size = pieced (i{end = o.end} : others)
    | otherwise = i : pieced rest
  where
    piece o = case Text.splitOn ":" o.what of ["piece", font, name] -> Just (font, name); _ -> Nothing
pieced [] = []

-- | The first pair of neighbours that stand otherwise to each other. Lengths are in the formula's size.
arrangement :: [Item] -> [Item] -> Maybe Text
arrangement a b = case [Text.unwords [i.what, j.what] <> ": " <> why | (i, j, i', j') <- List.zip4 a (drop 1 a) b (drop 1 b), Just why <- [changed i j i' j']] of
    why : _ -> Just why
    [] -> Nothing
  where
    changed i j i' j'
        -- the scripts of the script size are 0.7 of the size, those of the next 0.5: ln (0.7 / 0.5) = 0.34
        | j.fixed, abs (log (j.size / j'.size)) > 0.24 = Just "size"
        -- between a subscript and a superscript are 0.5, and TeX's styles raise a superscript by 0.29 to 0.41
        | i.fixed, j.fixed, abs ((j.y - i.y) - (j'.y - i'.y)) > 0.3 * reach = Just "height"
        | goesBack i j, goesOn i' j' || goesBack i' j', goesOn i j = Just "place"
        | otherwise = Nothing
    -- fractions, fences and operators have other heights in displays and in text
    reach = if all (.fixed) a then 1 else 2 :: Double
    goesBack i j = j.x - i.end < -0.25
    goesOn i j = j.x - i.end > -0.05
