-- | A page's lines as Markdown: headings, paragraphs, displays, lists, footnotes and tables.
module Merkavah.Viewing.PDF.Internal.Blocks (Block (..), Document (..), Places (..), documentOf, blocks, written, headed, noteOf) where

import Control.Applicative ((<|>))
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isUpper)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Box
import Merkavah.Viewing.PDF.Internal.Formula
import Merkavah.Viewing.PDF.Internal.Lines
import Merkavah.Viewing.PDF.Internal.Symbols (Style (..))
import Merkavah.Viewing.PDF.Internal.Text
import Merkavah.Viewing.PDF.Internal.Trace (Area (..))

-- | A piece of Markdown, and the glyphs and formulas in it. A note belongs at the end of its page.
data Block = Block {text :: Text, marks :: [Int], formulas :: [Formula], isNote :: Bool}

-- | What holds for all of a document's pages.
data Document = Document
    { bodySize :: Double
    , vocabulary :: Set Text
    -- ^ its words, with their hyphens, for those that a line's end cuts
    }

-- | What a page's blocks say of a place on it.
data Places = Places
    { named :: Area -> Text
    -- ^ where it is
    , addressAt :: Area -> Maybe Text
    -- ^ of the link there
    }

documentOf :: [[Line]] -> Document
documentOf pages = Document{bodySize, vocabulary}
  where
    texts = map (.plain) (concat pages)
    vocabulary = Set.fromList [Text.toLower (Text.dropAround (not . isAlphaNum) word) | (before, t) <- zip ("" : texts) texts, word <- uncut (drop (if isCut before then 1 else 0) (Text.words t))]
    -- the last word of a line may be cut, and then the first of the next is its end
    uncut ws = case List.unsnoc ws of Just (before, lastWord) | isCut lastWord -> before; _ -> ws
    isCut t = any (`Text.isSuffixOf` t) ["-", "\xad"]
    -- the largest of the common ones, as a long appendix may be smaller
    bodySize = maximum (0 : [size | (size, n) <- Map.toList sizes, 2 * n > maximum sizes])
    sizes = Map.fromListWith (+) [(rounded l.frame.size, length l.atoms) | l <- concat pages]
    rounded v = fromIntegral (round (v * 10) :: Int) / 10

-- | The left and right ends of a column of text, and from where to where it goes down the page.
data Column = Column {left, right, top, bottom :: Double, count :: Int}

-- | The columns of a page, by where lines start and end. An abstract may go over two of them.
columnsOf :: Document -> [Line] -> [Column]
columnsOf document ls = foldl' add [] (List.sortBy (comparing (Down . length)) (List.groupBy (\a b -> abs (a.area.left - b.area.left) < 1.5) (List.sortBy (comparing (.area.left)) full)))
  where
    -- lines of text, but for those of footnotes and captions, which are 0.8 to 0.9 of its size, and for displays
    full = [l | l <- ls, abs (l.frame.size - document.bodySize) < 0.15 * document.bodySize, length (wordsOf l) > 4]
    add done same = case NonEmpty.nonEmpty same of
        -- the lines of a list are not a column of their own
        Just some@(l :| more) | column <- columnFrom l some, length more > (if any (overlaps column) done then 4 else 0), not (any (within column) done) -> done <> [column]
        _ -> done
    columnFrom l some = let area = areaOf some in Column{left = l.area.left, right = commonest (map (.area.right) (NonEmpty.toList some)), top = area.top, bottom = area.bottom, count = length some}
    overlaps a b = a.left < b.right && b.left < a.right
    -- microtype lets stops hang out by a point or two
    within a b = a.left > b.left - 2 && a.right < b.right + 2 && a.top < b.top + 2 && a.bottom > b.bottom - 2
    commonest values = maximum (0 : take 1 (map (foldl' max 0) (List.sortBy (comparing (Down . length)) (List.groupBy (\a b -> abs (a - b) < 1.5) (List.sort values)))))

-- | The blocks of a page, for which it needs its places.
blocks :: Document -> Places -> [Line] -> [Block]
blocks document places ls = go body <> map noted (go notes)
  where
    (body, notes) = withoutNotes Nothing ls
    -- a footnote interrupts what goes on in the next column or on the next page
    withoutNotes before = \case
        [] -> ([], [])
        l : rest
            | isBar l, isShort l, some@(first : _) <- smallBelow l rest, baselineOf l - baselineOf first < 3 * first.frame.size, not (any (isUnder l) rest) -> apart' some (drop (length some) rest)
            -- that of an author's address may have no rule
            | isInterrupted before l, some <- l : smallBelow l rest, next : _ <- drop (length some) (l : rest), not (isBar next), not (isSmall next), baselineOf next > baselineOf l -> apart' some (drop (length some) (l : rest))
            | otherwise -> let (others, found) = withoutNotes (Just l) rest in (l : others, found)
      where
        apart' some rest = let (others, found) = withoutNotes before rest in (others, some <> found)
    isSmall l = l.frame.size < 0.95 * document.bodySize
    smallBelow l = takeWhile (\n -> not (isBar n) && isSmall n && baselineOf n < baselineOf l && n.area.left > l.area.left - 2 * n.frame.size && n.area.left < (columnOf l).right)
    -- \\footnoterule is 0.4 of a column
    isShort l = let column = columnOf l in l.area.right - l.area.left < 0.5 * (column.right - column.left) && abs (l.area.left - column.left) < document.bodySize
    -- a table has more of them
    isUnder l n = isBar n && baselineOf n < baselineOf l && n.area.left < l.area.right && n.area.right > l.area.left
    isInterrupted before l = case before of
        Just b -> not (isBar b) && not (isSmall b) && isSmall l && not (isBar l) && baselineOf l < baselineOf b && (columnOf l).left == (columnOf b).left && length (wordsOf l) > 4 && not (startsItem l) && not (any (`Text.isPrefixOf` l.plain) ["Fig", "Tab", "Alg"])
        Nothing -> False
    noted block = Block{text = maybe block.text (\(label, text) -> "[^" <> label <> "]: " <> text) (noteOf block.text), marks = block.marks, formulas = block.formulas, isNote = True}
    columns = columnsOf document ls
    -- of those that a line is in, the one that has lines nearest to its height. The page's own margins serve a line outside of every column.
    columnOf l = case List.sortBy (comparing (\c -> (outside l c, away l c, Down c.count))) [c | c <- columns, l.area.left < c.right, l.area.right > c.left] of
        c : _ -> c
        [] -> Column{left = minimum (l.area.left : map (.area.left) ls), right = maximum (l.area.right : map (.area.right) ls), top = 0, bottom = 0, count = 0}
    outside l c = l.area.left < c.left - 2 * l.frame.size || l.area.right > c.right + 2 * l.frame.size
    away l c = max 0 (max (baselineOf l - c.top) (c.bottom - baselineOf l))
    isBar l = (NonEmpty.head l.boxes).kind == Bar

    go [] = []
    go (l : rest)
        | isBar l, Just (table, after) <- tableFrom document places l rest = table : go after
        | isBar l = go rest
        | Just (level, more, after) <- heading l rest = headed document places level (l : more) : go after
        | Just d <- display l = let (whole, after) = numbered d rest in whole : go after
        | otherwise = let (more, after) = paragraph l rest in written document places (l : more) : go after

    heading l rest
        | null l.atoms || Text.length title > 200 || not (Text.any isAlpha title) = Nothing
        | bigger || bold && short && (isJust number || known || loose) || spelled = Just (level, more, after)
        | otherwise = Nothing
      where
        column = columnOf l
        (more, after) = goingOn l rest
        -- a heading's lines are up to 1.5 of its size apart, and the next heading is further, or numbered
        goingOn above = \case
            n : others | not (isBar n), sameLook n, not (startsNumber n), let down = baselineOf above - baselineOf n, down > 0, down < 1.8 * l.frame.size -> let (some, others') = goingOn n others in (n : some, others')
            others -> ([], others)
        title = l.plain
        -- \\large is 1.2 of \\normalsize at 10 pt, and 1.1 at 11 and 12, where headings are bold
        bigger = l.frame.size > 1.12 * document.bodySize && length (filter (not . isWordAtom) l.atoms) * 3 < length l.atoms
        bold = all isBoldAtom l.atoms
        sameLook n = abs (n.frame.size - l.frame.size) < 0.1 && isBoldLine n == bold && (bigger || bold)
        isBoldLine n = all isBoldAtom n.atoms
        short = l.area.right < column.right - 2 * l.frame.size || l.area.left > column.left + l.frame.size
        loose = l.area.left > column.left + 2 * l.frame.size && abs ((l.area.left + l.area.right) / 2 - (column.left + column.right) / 2) < l.frame.size
        number = numberOf title
        startsNumber n = isJust (numberOf n.plain)
        known = Text.toLower (Text.dropWhileEnd (== '.') title) `elem` ["abstract", "references", "acknowledgments", "acknowledgements", "acknowledgment", "appendix", "contents", "introduction", "conclusion", "conclusions", "bibliography"]
        -- amsart sets the titles of its sections in small capitals, in the middle
        spelled = all capital l.atoms && (isJust number || known) && loose
        capital a = case a.nucleus.kind of Word style -> style.smallCaps || Text.all (not . isLower) a.nucleus.latex; _ -> False
        level
            -- \\LARGE, a title's, is 1.7 of \\normalsize, and \\Large, a section's, 1.4
            | l.frame.size > 1.6 * document.bodySize = 1
            | Just n <- number = 1 + max 1 (length (filter (not . Text.null) (Text.splitOn "." n)))
            | otherwise = 2 :: Int
    -- 2.1, IV, A. or A.1
    numberOf title = case Text.words title of
        n : _ : _ | number <- Text.dropWhileEnd (== '.') n, not (Text.null number), arabic number || roman number || Text.any (== '.') n && lettered number -> Just number
        _ -> Nothing
    arabic number = Text.all (\c -> isDigit c || c == '.') number && Text.length number < 9
    roman = Text.all (`elem` ("IVX" :: String))
    lettered number = let (letter, others) = Text.splitAt 1 number in Text.all isUpper letter && Text.all (\c -> isDigit c || c == '.') others
    isBoldAtom a = case a.nucleus.kind of Word style -> style.bold; Sign _ -> "\\boldsymbol" `Text.isPrefixOf` a.nucleus.latex; _ -> False
    isWordAtom a = case a.nucleus.kind of Word _ -> True; _ -> False

    -- a formula on its own: in the middle or numbered, and with little text
    display l
        | l.isProse || isBar l || null inner || not (any isFormula parts) || wordy || startsItem l = Nothing
        | centred || isJust tag || isTall = Just (l, inner, tag)
        | otherwise = Nothing
      where
        column = columnOf l
        (inner, tag) = tagged column l
        parts = spans l.frame inner
        isFormula s = case s.look of Mathematics _ -> True; _ -> False
        -- "for all" and "if" are in displays too, but there is less of them than of the formula
        wordy = 10 * sum [Text.length (Text.filter isAlpha s.text) | s <- parts, not (isFormula s)] > 3 * sum (map (length . (.marks)) parts)
        -- a paragraph's first line is indented too, but full
        centred = l.area.left > column.left + 0.8 * l.frame.size && (isJust tag || l.area.right < column.right - 0.8 * l.frame.size && (inMiddle || startsFormula))
        inMiddle = abs ((l.area.left + l.area.right) / 2 - (column.left + column.right) / 2) < 0.06 * (column.right - column.left)
        -- a line of an align, or a display with fleqn, whose margin is that of lists, 2.5 em
        startsFormula = l.area.left > column.left + 2.5 * l.frame.size && all isFormula (take 1 parts)
        isTall = any (\a -> case a.nucleus.kind of Operator isLarge -> isLarge; Centred -> a.nucleus.area.top - a.nucleus.area.bottom > 2 * l.frame.size; _ -> False) l.atoms && not (any (\s -> not (isFormula s) && Text.length (Text.filter isAlpha s.text) > 3) parts)

    -- a number in brackets at the margin, with what is left without it
    tagged column l = case List.unsnoc l.atoms of
        _ | (before, n) <- fromEnd, Just t <- tagOf n, null before || distance before n > 1.2 * l.frame.size || l.area.right > column.right - l.frame.size && distance before n > 0.45 * l.frame.size -> (before, Just (t, n))
        _ | (n, after) <- fromStart, Just t <- tagOf n, not (null after), distance n after > 1.2 * l.frame.size, l.area.left < column.left + l.frame.size -> (after, Just (t, n))
        _ -> (l.atoms, Nothing)
      where
        fromEnd = let (n, before) = List.break ((== "(") . (.nucleus.latex)) (reverse l.atoms) in case before of open : earlier -> (reverse earlier, open : reverse n); [] -> (l.atoms, [])
        fromStart = let (n, after) = List.break ((== ")") . (.nucleus.latex)) l.atoms in (n <> take 1 after, drop 1 after)
        distance a b = case (List.unsnoc a, b) of (Just (_, x), y : _) -> (atomArea y).left - (atomArea x).right; _ -> 0
        tagOf n = case Text.stripPrefix "(" (plainOf n) >>= Text.stripSuffix ")" of
            Just t | not (Text.null t), Text.length t < 10, Text.all (\c -> isAlphaNum c || c `elem` (".-'*" :: String)) t, Text.any isDigit t || Text.length t < 3 -> Just t
            _ -> Nothing
    -- the number of several rows is written after the last
    numbered (l, inner, tag) rest
        | Nothing <- tag, n : after <- rest, not (isBar n), ([], Just t) <- tagged (columnOf n) n = (displayed l inner (Just t), after)
        | otherwise = (displayed l inner tag, rest)
    displayed l inner tag = case NonEmpty.nonEmpty inner of
        Nothing -> Block{text = "", marks = [], formulas = [], isNote = False}
        Just some ->
            let formula = formulaOf l.frame True some
             in Block{text = "$$" <> formula.latex <> maybe "" (\(t, _) -> " \\tag{" <> t <> "}") tag <> "$$" <> doubt places formula, marks = formula.marks <> maybe [] (concatMap (\a -> concatMap (.marks) (boxesOf a)) . snd) tag, formulas = [formula], isNote = False}

    -- the lines after the first that go on with its paragraph
    paragraph l = \case
        n : rest
            | not (isBar n), Nothing <- display n, Nothing <- heading n rest, continues l n -> let (more, after) = paragraph n rest in (n : more, after)
        rest -> ([], rest)
    continues l n = abs (n.frame.size - l.frame.size) < 0.6 && (sameColumn && not wide || nextColumn) && not indented && not (startsItem n || startsNote n)
      where
        column = columnOf n
        before = columnOf l
        down = baselineOf l - baselineOf n
        sameColumn = down > 0 && column.left == before.left
        nextColumn = l.area.right > before.right - 3 * l.frame.size && not sameColumn
        -- lines are 1.2 of their size apart, and 1.67 with double spacing, but more where something tall is in them
        wide = down > 1.75 * l.frame.size + max 0 (n.area.top - baselineOf n - n.frame.size) + max 0 (baselineOf l - l.area.bottom - 0.3 * l.frame.size)
        -- \\parindent is 1.5 em, and at least 1
        indented
            | down < 0 = n.area.left > column.left + 0.8 * n.frame.size && n.area.left < column.left + 3 * n.frame.size
            | otherwise = n.area.left > l.area.left + 0.8 * n.frame.size && n.area.left < l.area.left + 3 * n.frame.size && l.area.left < column.left + 0.8 * n.frame.size && n.area.left > column.left + 0.8 * n.frame.size && not (startsItem l)

-- | The label of a note, and its text.
noteOf :: Text -> Maybe (Text, Text)
noteOf text = case Text.breakOn "]" <$> Text.stripPrefix "[^" text of
    Just (label, after) | not (Text.null after) -> Just (label, Text.strip (Text.drop 1 after))
    _ -> Nothing

-- | Whether the line begins with a raised number or sign.
startsNote :: Line -> Bool
startsNote l = or [side == Before True && Text.length (plainNote mark.latex) < 4 | a : _ <- [l.atoms], (side, mark) <- a.scripts]

startsItem :: Line -> Bool
startsItem l = isJust (itemOf l) || startsSection
  where
    -- the lines of a table of contents
    startsSection = case Text.words l.plain of
        n : _ : _ -> Text.length n < 9 && Text.count "." n > 1 && "." `Text.isSuffixOf` n && Text.all (\c -> isDigit c || c == '.') n
        _ -> False

-- | The label of a list's item, of a reference or of a footnote, with how many atoms it takes.
itemOf :: Line -> Maybe (Text, Int)
itemOf l = case l.atoms of
    a : _ | a.nucleus.latex `elem` ["\\bullet", "\x2022", "\x2023", "\x25e6", "\x25aa", "\\blacktriangleright"], null a.scripts -> Just ("-", 1)
    a : b : _ | a.nucleus.latex `elem` ["\x2013", "-", "\\ast", "*", "\\circ"], null a.scripts, spaceAfter a b -> Just ("-", 1)
    _ -> listToMaybe [("- " <> label, n) | n <- [2 .. 5], (some, next : _) <- [splitAt n l.atoms], label <- [plainOf some], isLabel label, (_, end) <- maybe [] pure (List.unsnoc some), spaceAfter end next]
  where
    spaceAfter a b = (atomArea b).left - (atomArea a).right > 0.2 * l.frame.size
    isLabel label = case Text.unsnoc label of
        Just (inner, ')') -> let t = Text.dropWhile (== '(') inner in short t
        Just (inner, ']') -> Text.isPrefixOf "[" inner && Text.length inner < 12 && Text.all (\c -> isAlphaNum c || c == '+') (Text.drop 1 inner)
        Just (inner, '.') -> Text.all isDigit inner && Text.length inner < 3
        _ -> False
    short t = not (Text.null t) && (Text.all isDigit t && Text.length t < 3 || Text.length t == 1 && Text.all isAlpha t || Text.all (`elem` ("ivx" :: String)) t)

-- | Lines as a heading, which is bold as it is.
headed :: Document -> Places -> Int -> [Line] -> Block
headed document places level some = Block{text = Text.replicate level "#" <> " " <> fromMaybe title (Text.stripPrefix "- " title), marks = whole.marks, formulas = whole.formulas, isNote = False}
  where
    whole = written document places some
    title = Text.replace "**" "" whole.text

spansOf :: Line -> [Span]
spansOf l = if l.isProse then proseSpans l.atoms else spans l.frame l.atoms

-- | Lines of text as one paragraph.
written :: Document -> Places -> [Line] -> Block
written document places ls = Block{text = prefix <> body, marks = concatMap (.marks) everything, formulas = [f | Span{look = Mathematics f} <- everything], isNote = False}
  where
    item = case ls of l : _ -> itemOf l; [] -> Nothing
    lined = map (\l -> spansOf l) ls
    everything = concat lined
    -- the text of the label is written before the paragraph
    (prefix, rest) = case (item, lined) of
        (Just ("-", _), first : more) -> ("- ", drop 1 first : more)
        (Just (label, _), first : more) | "- " `Text.isPrefixOf` label -> ("- ", first : more)
        _ -> ("", lined)
    body = Text.strip ((if any (.isProse) ls then withoutLeaders else id) (emphasised places (joinedLines document rest)))
    -- the dots that lead to a page number
    withoutLeaders t = case Text.breakOn "...." t of
        (before, "") -> before
        (before, dots) -> Text.stripEnd before <> " \x2026 " <> withoutLeaders (Text.dropWhile (`elem` (". " :: String)) dots)

-- | The spans of all lines in a row, with the words that were cut at the ends of lines whole again.
joinedLines :: Document -> [[Span]] -> [Span]
joinedLines document = \case
    [] -> []
    [l] -> l
    [] : more -> joinedLines document more
    l : more -> case (List.unsnoc l, joinedLines document more) of
        (Just (before, end), next : after)
            | Plain _ <- end.look
            , Plain _ <- next.look
            , Just cut <- Text.stripSuffix "-" end.text <|> Text.stripSuffix "\xad" end.text
            , Text.any isAlpha (wordBefore before <> cut) || Text.null cut && not (null before) ->
                let first = lastWord (Text.concat (map (.text) (reverse (sinceSpace (reverse before)))) <> cut)
                    second = Text.takeWhile isAlpha next.text
                 in before <> [Span{look = end.look, text = cut <> (if not ("\xad" `Text.isSuffixOf` end.text) && hyphenated first second then "-" else ""), spaced = end.spaced, marks = end.marks, area = end.area}, next{spaced = False}] <> after
            | otherwise -> l <> (next{spaced = True} : after)
        (_, after) -> l <> after
  where
    wordBefore before = maybe "" ((.text) . snd) (List.unsnoc before)
    -- the spans up to the last space
    sinceSpace = \case
        s : more
            | s.spaced -> [s]
            | otherwise -> s : sinceSpace more
        [] -> []
    lastWord = Text.takeWhileEnd (\c -> isAlphaNum c || c == '-')
    known word = Text.toLower word `Set.member` document.vocabulary
    -- the paper may have the word elsewhere. TeX hyphenates words, and cuts at a hyphen where there is one.
    hyphenated first second
        -- TeX hyphenates after letters alone
        | not (Text.any isAlpha (Text.takeEnd 1 first)) = True
        | known (first <> "-" <> second) = True
        | known (first <> second) = False
        | Text.any isUpper (Text.take 1 second) || Text.any isDigit second = True
        -- what TeX cuts off is rarely a word, but for short ones
        | otherwise = Text.length first > 2 && known second && (Text.length second > 4 || known first)

-- | Spans as Markdown, with the emphasis around as many of them as have it, and links around that.
emphasised :: Places -> [Span] -> Text
emphasised places = Text.concat . map linked . List.groupBy (\a b -> addressOf a == addressOf b) . filter (not . Text.null . (.text))
  where
    addressOf s = case s.look of Note -> Nothing; _ -> places.addressAt s.area
    linked run = case mapMaybe addressOf (take 1 run) of
        [address]
            | Text.any isAlphaNum plain -> space <> (if bare core == bare address then opening <> address <> closing else "[" <> shown' <> "](" <> Text.concatMap encoded address <> ")")
          where
            (space, shown') = Text.span (== ' ') (inEmphasis run)
            plain = Text.concat (map (.text) run)
            (opening, rest) = Text.span isAround plain
            (core, closing) = (Text.dropWhileEnd isAround rest, Text.takeWhileEnd isAround rest)
        _ -> inEmphasis run
    isAround c = c `elem` ("()<>[].,;:" :: String)
    -- people write an address without its scheme, and a line's end takes its hyphens
    bare = Text.dropWhileEnd (== '/') . Text.filter (/= '-') . without ["https://", "http://", "mailto:", "www.", "doi.org/", "doi:"] . Text.toLower
    without prefixes t = foldl' (\rest prefix -> fromMaybe rest (Text.stripPrefix prefix rest)) t prefixes
    encoded = \case '(' -> "%28"; ')' -> "%29"; ' ' -> "%20"; c -> Text.singleton c
    inEmphasis = Text.concat . go . map (map snd) . List.groupBy (\a b -> fst a == fst b) . settled Nothing
    go [] = []
    go (run@(first : _) : more) = (if first.spaced && not (isEnd first) then " " else "") : wrap (maybe none emphasis (List.find (not . isStop) run)) (Text.concat (zipWith (\i s -> (if s.spaced && i > (0 :: Int) && not (isEnd s) then " " else "") <> shown s) [0 ..] run)) : go more
    go ([] : more) = go more
    none = (False, False, False)
    -- a stop between two words has their emphasis
    settled before = \case
        s : more
            | isStop s, Just e <- before, e' : _ <- [emphasis o | o <- dropWhile isStop more], e == e' -> (e, s) : settled before more
            | otherwise -> let e = emphasis s in (e, s) : settled (Just e) more
        [] -> []
    -- a slanted letter leans into the space before a stop
    isEnd s = case s.look of Plain _ -> Text.take 1 s.text `elem` [".", ",", ";", ":", ")"]; _ -> False
    isStop s = case s.look of Plain _ -> not (Text.any isAlphaNum s.text); _ -> False
    emphasis s = case s.look of
        Plain style | Text.any isAlphaNum s.text -> (style.bold, style.italic, style.typewriter)
        _ -> none
    wrap (bold, italic, typewriter) t
        | typewriter = "`" <> Text.replace "\\" "" t <> "`"
        | bold && italic = "***" <> t <> "***"
        | bold = "**" <> t <> "**"
        | italic = "*" <> t <> "*"
        | otherwise = t
    shown s = case s.look of
        Mathematics f -> "$" <> f.latex <> "$" <> doubt places f
        Note -> "[^" <> s.text <> "]"
        Raised -> "<sup>" <> s.text <> "</sup>"
        Lowered -> "<sub>" <> s.text <> "</sub>"
        Plain _ -> Text.concatMap (\c -> if c `elem` ("$*_`" :: String) then "\\" <> Text.singleton c else Text.singleton c) s.text

-- | What the reader is told of a formula that can't be right.
doubt :: Places -> Formula -> Text
doubt places f = if f.doubtful then " [unsure of this formula, " <> places.named f.area <> "]" else ""

-- | A table between rules of one width, from the first of them on.
tableFrom :: Document -> Places -> Line -> [Line] -> Maybe (Block, [Line])
tableFrom document places top rest = case [i | (i, l) <- zip [0 ..] region, isBar l, aligned l] of
    ends@(_ : _)
        | rows <- rowsAt (filter (not . isBar) (take (maximum ends) region))
        , columns <- columnsIn rows
        , length rows > 1
        , length columns > 1 ->
            Just (render rows columns, drop (maximum ends + 1) rest)
    _ -> Nothing
  where
    isBar l = (NonEmpty.head l.boxes).kind == Bar
    aligned l = abs (l.area.left - top.area.left) < 2 && abs (l.area.right - top.area.right) < 2
    region = takeWhile (\l -> l.area.left > top.area.left - 12 && l.area.right < top.area.right + 12 && baselineOf l < baselineOf top + 1) rest
    -- lines of one height are one row
    rowsAt inner = map (concatMap chunks) (List.groupBy (\a b -> abs (baselineOf a - baselineOf b) < 0.3 * a.frame.size) inner)
    -- \tabcolsep twice is 1.2 em, and a space in a cell at most 0.5
    chunks l = chunk l.frame [] l.atoms
    chunk frame done = \case
        [] -> [(frame, reverse done) | not (null done)]
        a : more
            | before : _ <- done, (atomArea a).left - (atomArea before).right > 0.75 * frame.size -> (frame, reverse done) : chunk frame [a] more
            | otherwise -> chunk frame (a : done) more
    extent (_, some) = (minimum (map ((.left) . atomArea) some), maximum (map ((.right) . atomArea) some))
    -- by the fullest rows first, so that a heading over several columns doesn't make one of them
    columnsIn rows = List.sort (foldl' add [] (concatMap (map extent) (List.sortBy (comparing (Down . length)) rows)))
    add done (l, r) = case List.partition (\(a, b) -> l < b && r > a) done of
        ([], far) -> (l, r) : far
        ([(a, b)], far) -> (min l a, max r b) : far
        _ -> done
    render rows columns = Block{text = Text.intercalate "\n" (zipWith (\i r -> r <> (if i == (0 :: Int) then "\n|" <> Text.replicate (length columns) " --- |" else "")) [0 ..] texts), marks = concatMap (.marks) cells, formulas = concatMap (.formulas) cells, isNote = False}
      where
        placed = [[[c | c <- row', columnAt c == i] | (i, _) <- zip [0 :: Int ..] columns] | row' <- rows]
        columnAt c = let (l, r) = extent c in fromMaybe 0 (List.findIndex (\(a, b) -> l < b && r > a) columns)
        made = map (map (\cs -> [cellOf c | c <- cs])) placed
        cells = concat (concat made)
        texts = ["| " <> Text.intercalate " | " [Text.replace "|" "\\|" (Text.unwords (map (.text) cs)) | cs <- row'] <> " |" | row' <- made]
    cellOf (frame, some) = let parts = if top.isProse then proseSpans some else spans frame some in Block{text = Text.strip (emphasised places (joinedLines document [parts])), marks = concatMap (.marks) parts, formulas = [f | Span{look = Mathematics f} <- parts], isNote = False}
