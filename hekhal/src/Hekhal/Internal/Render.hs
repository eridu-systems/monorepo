-- | What a text looks like, apart from where its selection is: the layout of its lines, which costs enough that it is made once for each width a text is drawn at. A 'Rendered' holds the 'Content' the layout is of, and the layouts made, which belong to that content: the only way to change the content is 'contentLens', whose setter makes a new 'Rendered' with no layouts if the content is different, and gives back the same one, layouts and all, if it isn't. So a layout can't be of text that has since changed, and one costs nothing to ask for again.
module Hekhal.Internal.Render (
    Flow (..),
    Collapse (..),
    Content (..),
    Rendered,
    LaidLine (..),
    rendered,
    content,
    contentLens,
    linesLens,
    flowLens,
    collapseLens,
    displayed,
    laidAt,
    rowsAt,
) where

import Data.Foldable (toList)
import Data.List (intercalate, (!?))
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import Data.Text (Text)
import Lens.Micro (Lens', lens)

import Data.Sequence qualified as Seq
import Data.Text qualified as Text

import Data.Char (isSpace)
import Hekhal.Cell (Cell (..), Layout, rowWidth, textWidth)
import Hekhal.Internal.Highlight (Syntax, Token (..), highlight)
import Hekhal.Internal.Layout.Justify (justify)
import Hekhal.Internal.Layout.Table (columnWidths, tableRow)
import Hekhal.Internal.Markdown (Emphasis (..), How (..), Piece (..), Prefix (..), TableCells (..), pieces)
import Hekhal.Internal.Memo (Table, at, tabulate)
import Hekhal.Internal.Terminal.Stream qualified as Stream
import Hekhal.Layout.Wrap (wrap)
import Replumb.Entry (Kind, indicator)

-- | How lines are laid out in rows: set flush to both edges, only wrapped, which an edited text is, as markdown, which sets prose flush and the rest as written, wrapped as Haskell source, whose tokens are highlighted and whose lines after the first are indented by a space, as a command's are under its parenthesis, as HaskellFlush is without the indent, wrapped wrapped and coloured as paths, each line as one of the kind it has in the list (its path and the indicator of its kind, which isn't coloured), as the rows of a table, a line a row whose cells a tab parts, each column set as its flow says (flush for `Justified`, its tokens coloured for `Haskell`, only wrapped for any other), or wrapped with the colours that escape sequences in the lines set (`Hekhal.Internal.Terminal.Stream`), which are no part of the text, or a row to each line, whatever its width.
data Flow = Justified | Wrapped | Markdown | Haskell | HaskellFlush | Listed [Kind] | Columns [Flow] | Ansi | Verbatim
    deriving (Eq, Show)

-- | Whether a text can show only its first line, and does.
data Collapse = Whole | Collapsed | Expanded
    deriving (Eq)

-- | Everything a layout is of: the lines, how they flow, and whether just the first row of them shows.
data Content = Content {lines :: Seq Text, flow :: Flow, collapse :: Collapse}
    deriving (Eq)

-- | A line's rows of cells, and the emphasis of each column of the line.
data LaidLine = LaidLine {displayRows :: [[Cell]], emphasisAt :: Int -> Emphasis, picture :: Maybe (Text, Int)}

-- | The lines a text shows, which its selection is of, and the layouts of them made so far. A Markdown text's lines are not the ones it is written in: its marks are gone.
data Rendered = Rendered {source :: Content, shown :: [Piece], layouts :: Table [LaidLine], heights :: Table Int}

-- | A content with no layouts made yet.
rendered :: Content -> Rendered
rendered c = Rendered c ps layouts (tabulate (sum . map (length . (.displayRows)) . at layouts))
  where
    ps = piecesOf c
    layouts = tabulate (laidAtKey (laidLines c ps))

piecesOf :: Content -> [Piece]
piecesOf c = case c.flow of
    Justified -> [Piece l (const Plain) Justify (Prefix "" "") | l <- toList c.lines]
    Wrapped -> [Piece l (const Plain) Wrap (Prefix "" "") | l <- toList c.lines]
    Markdown -> pieces (Text.intercalate "\n" (toList c.lines))
    Ansi -> [Piece plain (Painted . styleAt) Wrap (Prefix "" "") | l <- toList c.lines, let (plain, styleAt) = Stream.lineOf l]
    Verbatim -> [Piece l (const Plain) Cut (Prefix "" "") | l <- toList c.lines]
    Listed kinds -> [Piece l (\column -> if column < Text.length l - Text.length (indicator kind) then Coloured kind else Plain) Wrap (Prefix "" "") | (l, kind) <- zip (toList c.lines) kinds]
    Columns flows -> [Piece (Text.unwords cells) (marked (rowMarks flows cells)) (TableRow (TableCells rows (map (== Justified) flows)) i) (Prefix "" "") | (i, cells) <- zip [0 ..] rows]
      where
        rows = map (Text.splitOn "\t") (toList c.lines)
    Haskell -> [Piece l (highlighted tokens) Wrap (Prefix padding padding) | (index, (l, tokens)) <- zip [0 :: Int ..] (zip (toList c.lines) (highlight (Text.intercalate "\n" (toList c.lines)))), let padding = if index == 0 then "" else " "]
    HaskellFlush -> [Piece l (highlighted tokens) Wrap (Prefix "" "") | (l, tokens) <- zip (toList c.lines) (highlight (Text.intercalate "\n" (toList c.lines)))]

highlighted :: [Token] -> Int -> Emphasis
highlighted tokens = marked (Seq.fromList (concat [replicate (Text.length token.text) token.syntax | token <- tokens]))

marked :: Seq (Maybe Syntax) -> Int -> Emphasis
marked marks column = maybe Plain Highlighted (Seq.lookup column marks >>= id)

rowMarks :: [Flow] -> [Text] -> Seq (Maybe Syntax)
rowMarks flows cells = Seq.fromList (intercalate [Nothing] [cellMarks flow cell | (flow, cell) <- zip (flows <> repeat Wrapped) cells])
  where
    cellMarks flow cell = case flow of
        Haskell -> concat [replicate (Text.length token.text) token.syntax | line <- highlight cell, token <- line]
        _ -> replicate (Text.length cell) Nothing

-- | What the rendered text was made from.
content :: Rendered -> Content
content r = r.source

-- | The content of a rendered text, which is rendered again when it changes.
contentLens :: Lens' Rendered Content
contentLens = lens (.source) (\old new -> if new == old.source then old else rendered new)

-- | The lines of a content.
linesLens :: Lens' Content (Seq Text)
linesLens = lens (.lines) (\c l -> c{lines = l})

-- | How a content's lines flow.
flowLens :: Lens' Content Flow
flowLens = lens (.flow) (\c f -> c{flow = f})

-- | Whether a content's lines are collapsed.
collapseLens :: Lens' Content Collapse
collapseLens = lens (.collapse) (\c k -> c{collapse = k})

-- | The lines that show: all, or the first when collapsed.
displayed :: Rendered -> Seq Text
displayed r = Seq.fromList (map (.text) (shownPieces r.source.collapse r.shown))

shownPieces :: Collapse -> [Piece] -> [Piece]
shownPieces collapse ps = case collapse of
    Collapsed -> take 1 ps
    _ -> ps

-- | The lines laid out for rows of that many columns, as many as there are lines shown. A collapsed text has one row, which ends in … if there is more of the text. | The lines laid out for rows of a width, the first row of the first line narrower by the float: the columns at its right that something else, such as a time stamp, is over, and that the rest of the text flows under.
laidAt :: Rendered -> Int -> Int -> [LaidLine]
laidAt r width float = at r.layouts (keyOf width float)

-- | How many rows the lines take when laid out for a width, as 'laidAt' gives them. Counting them makes no cells: a text that is never shown has only its numbers of rows in memory, so a long history costs what is on its screen and not what its text is.
rowsAt :: Rendered -> Int -> Int -> Int
rowsAt r width float = at r.heights (keyOf width float)

keyOf :: Int -> Int -> Int
keyOf width float = float * keyWidths + min (keyWidths - 1) width

laidAtKey :: (Int -> Int -> a) -> Int -> a
laidAtKey laid key = laid (key `mod` keyWidths) (key `div` keyWidths)

keyWidths :: Int
keyWidths = 65536

laidLines :: Content -> [Piece] -> Int -> Int -> [LaidLine]
laidLines c ps width float = [LaidLine (rowsOf p floating) p.emphasisAt (case p.how of ImageBox name rows | c.collapse /= Collapsed -> Just (name, rows); _ -> Nothing) | (p, floating) <- zip (shownPieces c.collapse ps) (float : repeat 0)]
  where
    -- their number is worked out apart, so that the lines above the ones on screen, which are only counted, have no cells in memory
    rowsOf p floating = promised (rowCount c ps width floating p) (pieceRows c ps width floating p)
    promised count rows
        | count <= 0 = []
        | otherwise = concat (take 1 rows) : promised (count - 1) (drop 1 rows)

rowCount :: Content -> [Piece] -> Int -> Int -> Piece -> Int
rowCount c ps width float p = length (pieceRows c ps width float p)
{-# NOINLINE rowCount #-}

pieceRows :: Content -> [Piece] -> Int -> Int -> Piece -> [[Cell]]
pieceRows c ps width float p = case (c.collapse, prefixed rowsFor) of
    (Collapsed, rows) -> [ellipsised (width - float) (length ps > 1 || length rows > 1) (concat (take 1 rows))]
    (_, rows) -> rows
  where
    prefixed rows = case rows of
        [] -> [prefixCells p.prefix.first]
        first : rest -> (prefixCells p.prefix.first <> first) : map (prefixCells p.prefix.rest <>) rest
    prefixCells text = [Cell character Nothing | character <- Text.unpack text]
    room = max 1 (width - textWidth p.prefix.rest)
    rowsFor = case p.how of
        Justify -> flowedAround justify room float p.text
        Wrap -> flowedAround wrap room float p.text
        Cut -> take 1 (wrap room p.text)
        Rule -> [replicate room (Cell '─' Nothing)]
        TableRow (TableCells rows justified) i -> tableRow [if flush then justify else wrap | flush <- justified <> repeat False] (columnWidths room rows) (fromMaybe [] (rows !? i))
        ImageBox _ rows -> replicate rows []
    ellipsised limit continues row
        | continues = trim limit row <> [Cell '…' Nothing]
        | otherwise = row
    trim limit cells = if rowWidth cells + 1 <= limit || null cells then cells else trim limit (init cells)

flowedAround :: Layout -> Int -> Int -> Text -> [[Cell]]
flowedAround layout width float text
    | float <= 0 = layout width text
    | otherwise = case layout (max 1 (width - float)) text of
        first : _ : _ ->
            let consumed = maximum (0 : [c + 1 | Cell{column = Just c} <- first])
                skipped = Text.length (Text.takeWhile isSpace (Text.drop consumed text))
                start = consumed + skipped
             in first : map (map (\cell -> cell{column = (+ start) <$> cell.column})) (layout width (Text.drop start text))
        rows -> rows
