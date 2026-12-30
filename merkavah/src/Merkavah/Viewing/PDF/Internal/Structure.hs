-- | The blocks of a tagged page, by what its elements say of themselves. The lines in them are made as in any text.
module Merkavah.Viewing.PDF.Internal.Structure (structured) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isDigit)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Blocks
import Merkavah.Viewing.PDF.Internal.Box (Box (..))
import Merkavah.Viewing.PDF.Internal.Formula (Frame (..))
import Merkavah.Viewing.PDF.Internal.Lines (Line (..))
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), Glyph (..), Tag (..))

-- | An element with what is in it, in the file's order.
data Element = Element {tag :: Tag, inner :: NonEmpty Part}

data Part = Bare (NonEmpty Glyph) | Inner Element

-- | What the names of elements mean here. Those that are nothing by themselves are what is in them.
data Kind = Heading Int | Paragraph | List | Item | Table | Row | Cell | Note | Code | Inline | Group
    deriving stock (Eq)

kindOf :: Tag -> Kind
kindOf tag = case tag.name of
    "Title" -> Heading 1
    "H" -> Heading 2
    name | Just level <- List.elemIndex name ["H1", "H2", "H3", "H4", "H5", "H6"] -> Heading (level + 1)
    "L" -> List
    "LI" -> Item
    "Table" -> Table
    "TR" -> Row
    "TH" -> Cell
    "TD" -> Cell
    "Note" -> Note
    "FENote" -> Note
    "Code" -> Code
    name
        | name `elem` ["P", "Caption", "BibEntry", "TOCI", "Formula"] -> Paragraph
        | name `elem` ["Span", "Link", "Reference", "Lbl", "LBody", "Em", "Strong", "Sub", "Quote", "Annot", "Ruby", "Warichu", "NonStruct", "NonDtruct"] -> Inline
        | otherwise -> Group

-- | The elements around glyphs in the file's order, by the runs that have the same around them. One that is left and come back to is still one.
partsOf :: [([Tag], NonEmpty Glyph)] -> [Part]
partsOf some = [part | (_, part) <- List.sortOn fst (bare <> elements)]
  where
    bare = [((NonEmpty.head (snd (NonEmpty.head runs))).order, Bare (snd =<< runs)) | runs <- NonEmpty.groupBy (\a b -> null (fst a) == null (fst b)) some, null (fst (NonEmpty.head runs))]
    elements = [((NonEmpty.head (snd (NonEmpty.last late))).order, Inner Element{tag, inner}) | (tag, late) <- Map.toList inside, let found = partsOf (reverse (NonEmpty.toList late)), Just inner <- [NonEmpty.nonEmpty found]]
    inside = Map.fromListWith (<>) [(tag, (more, run) :| []) | (tag : more, run) <- some]

glyphsOf :: Part -> [Glyph]
glyphsOf = List.sortOn (.order) . go
  where
    go = \case
        Bare some -> NonEmpty.toList some
        Inner element -> concatMap go element.inner

-- | Siblings by where they are in the tree, which is the order for reading, also where the file draws them in another. Bare text has no place there, and stays after what it follows.
inOrder :: [Part] -> [Part]
inOrder = map snd . List.sortOn fst . placed (-1)
  where
    placed before = \case
        [] -> []
        part@(Inner element) : more -> (element.tag.index, part) : placed element.tag.index more
        part : more -> (before, part) : placed before more

notesIn :: Element -> [Element]
notesIn element = concat [if kindOf e.tag == Note then [e] else notesIn e | Inner e <- NonEmpty.toList element.inner]

withoutNotes :: Element -> Maybe Element
withoutNotes element = Element element.tag <$> NonEmpty.nonEmpty (mapMaybe kept (NonEmpty.toList element.inner))
  where
    kept = \case
        Inner e
            | kindOf e.tag == Note -> Nothing
            | otherwise -> Inner <$> withoutNotes e
        bare -> Just bare

structured :: Document -> Places -> ([Glyph] -> [Line]) -> ([Line] -> [Block]) -> [Glyph] -> [Block]
structured document places linesOf untagged glyphs = foldl' insert (group (partsOf [(reverse (NonEmpty.head run).within, run) | run <- NonEmpty.groupBy (\a b -> a.within == b.within) tagged])) (untagged (linesOf bare))
  where
    (bare, tagged) = List.partition (null . (.within)) glyphs
    -- what has no tag is where the file draws it
    insert some block = let (before, after) = List.span (\b -> maximum (0 : b.marks) < minimum (maxBound : block.marks)) some in before <> (block : after)

    group :: [Part] -> [Block]
    group parts = concatMap together (List.groupBy (\a b -> isInline a && isInline b) (inOrder parts))
    together run
        | all isInline run = untagged (linesOf (List.sortOn (.order) (concatMap glyphsOf run)))
        | otherwise = concat [blocksOf element | Inner element <- run]
    isInline = \case
        Bare _ -> True
        Inner element -> kindOf element.tag `elem` [Inline, Code] && not (hasBlocks element) && (kindOf element.tag /= Code || isOneLine (glyphsOf (Inner element)))
    isOneLine some = and (zipWith (\a b -> abs (a.y - b.y) < 0.5 * a.size) some (drop 1 some))
    hasBlocks element = or [kindOf e.tag `notElem` [Inline, Group, Code] || hasBlocks e | Inner e <- NonEmpty.toList element.inner]

    blocksOf element = case kindOf element.tag of
        -- a note may be in the sentence that it is for
        kind | isText kind, notes@(_ : _) <- notesIn element -> maybe [] blocksOf (withoutNotes element) <> concatMap blocksOf notes
        Heading level | not (hasBlocks element), size < 200 -> [headed document places level ls | ls <- [linesOf glyphsIn], not (null ls)]
        Table -> tableOf element
        List -> inside
        Item -> itemsOf element
        Note -> map noted (if hasBlocks element then inside else [paragraph glyphsIn])
        Code | several@(_ : _ : _) <- linesOf glyphsIn -> [codeOf several]
        kind | kind `elem` [Inline, Group] || hasBlocks element -> inside
        Paragraph | l : _ <- linesOf glyphsIn, l.frame.size < 0.95 * document.bodySize, block <- paragraph glyphsIn, isJust (noteOf block.text) -> [noted block]
        _ -> [paragraph glyphsIn]
      where
        inside = group (NonEmpty.toList element.inner)
        glyphsIn = glyphsOf (Inner element)
        size = length glyphsIn
    paragraph = written document places . linesOf
    isText = \case Paragraph -> True; Heading _ -> True; _ -> False

    -- the label may be an element, or the text's first word
    itemsOf element = case (label, contents) of
        (_, []) -> [paragraph labelGlyphs | not (null labelGlyphs)]
        (_, first : more) -> first{text = "- " <> (if Text.any isAlphaNum label then label <> " " else "") <> fromMaybe first.text (Text.stripPrefix "- " first.text), marks = map (.order) labelGlyphs <> first.marks} : map indented more
      where
        (labels, others) = List.partition isLabel (unwrapped element)
        labelGlyphs = concatMap glyphsOf labels
        label = if null labelGlyphs then "" else Text.strip (Text.dropWhile (== '-') (Text.strip (paragraph labelGlyphs).text))
        contents = filter (not . Text.null . (.text)) (group others)
        isLabel = \case Inner e -> e.tag.name == "Lbl"; Bare _ -> False
    unwrapped element = concat [case part of Inner e | e.tag.name == "LBody" -> NonEmpty.toList e.inner; _ -> [part] | part <- NonEmpty.toList element.inner]
    indented block = block{text = Text.intercalate "\n" (map ("  " <>) (Text.lines block.text))}

    noted block = Block{text = maybe block.text (\(label, text) -> "[^" <> label <> "]: " <> text) (noteOf block.text <|> labelled block.text), marks = block.marks, formulas = block.formulas, isNote = True}

    -- its number may be as large as its text
    labelled text = let (label, rest) = Text.span isDigit text in if not (Text.null label) && Text.length label < 4 && " " `Text.isPrefixOf` rest then Just (label, Text.strip rest) else Nothing

    codeOf several = Block{text = "```\n" <> Text.intercalate "\n" (map line several) <> "\n```", marks = concatMap (concatMap (.marks) . (.boxes)) several, formulas = [], isNote = False}
      where
        margin = minimum (map (.area.left) several)
        -- the letters of a font for code are 0.6 em wide, as in Courier
        line l = Text.replicate (max 0 (round ((l.area.left - margin) / (0.6 * l.frame.size)))) " " <> l.plain

    tableOf element
        | length columns < 2 = group (NonEmpty.toList element.inner)
        | otherwise = captions <> [Block{text = Text.intercalate "\n" (withHeader (map rowOf cells)), marks = concatMap (.marks) contents, formulas = concatMap (.formulas) contents, isNote = False}]
      where
        rows = [[(c.tag.index, c) | Inner c <- inOrder (NonEmpty.toList r.inner)] | r <- rowsIn element]
        columns = Set.toAscList (Set.fromList (map fst (concat rows)))
        cells = [[maybe [] (\c -> group (NonEmpty.toList c.inner)) (List.lookup column row) | column <- columns] | row <- map settled rows]
        -- a row beside a cell that goes over several rows has fewer cells, which only their places tell apart
        settled row
            | isFull row = row
            | otherwise = snd (foldl' (\(least, done) (own, c) -> let column = columnFor least own c in (column + 1, done <> [(column, c)])) (0, []) row)
        columnFor least own c = case [(negate (overlap (l, r) (extent c)), column) | (column, (l, r)) <- Map.toList extents, column >= least, overlap (l, r) (extent c) > 0] of
            [] -> max least own
            near -> snd (minimum near)
        extents = Map.fromListWith (\(a, b) (l, r) -> (min a l, max b r)) [(column, extent c) | row <- rows, isFull row, (column, c) <- row]
        isFull row = map fst row == columns
        extent c = let some = glyphsOf (Inner c) in (minimum (map (.x) some), maximum (map (\g -> g.x + g.advance) some))
        overlap (a, b) (l, r) = min b r - max a l
        contents = concat (concat cells)
        captions = concat [blocksOf e | Inner e <- NonEmpty.toList element.inner, kindOf e.tag == Paragraph]
        rowOf row = "| " <> Text.intercalate " | " [Text.replace "|" "\\|" (Text.unwords (Text.lines (Text.unwords (map (.text) cell)))) | cell <- row] <> " |"
        withHeader = \case
            header : more -> header : ("|" <> Text.replicate (length columns) " --- |") : more
            [] -> []
    rowsIn element = concat [if kindOf e.tag == Row then [e] else rowsIn e | Inner e <- inOrder (NonEmpty.toList element.inner), kindOf e.tag `elem` [Row, Group]]
