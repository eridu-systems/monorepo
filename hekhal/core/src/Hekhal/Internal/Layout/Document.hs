-- | Markdown as blocks in a width, one under another: a paragraph is one, and so is each row of a table and each line of code. The list is lazy, so that a long text is parsed whole but laid out no further than it is seen.
module Hekhal.Internal.Layout.Document (
    Block (..),
    moved,
    beside,
    under,
    document,
    typed,
    source,
    printed,
    clock,
    timeText,
    wordsIn,
    said,
    aside,
    naturalWidth,
    baseStyle,
    lineHeight,
    columnGap,
    shares,
) where

import Data.List (transpose, zipWith4)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Dub.Markdown (Markdown)
import Dub.Markdown.Tree (Alignment (..), Inline (..), Marker (..), parse)
import Dub.Markdown.Tree qualified as Tree
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Highlight (Syntax (..), Token (..), highlight)
import Hekhal.Internal.Layout.Paragraph (Row (..), Setting (..), Span (..), set)
import Hekhal.Internal.Layout.Paragraph qualified as Paragraph
import Hekhal.Internal.Shape (Fonts, Metrics (..), metrics)
import Hekhal.Scene (Face (..), Ink (..), Item (..), Lead (..), Rectangle (..), Run (..), Style (..), Weight (..))
import Hekhal.View qualified as View

-- | What is laid out in one piece, placed from its left top corner.
data Block = Block {height :: Double, items :: [Item]}
    deriving (Eq, Show)

moved :: Double -> Double -> Item -> Item
moved right down = \case
    Fill place ink -> Fill (shifted place) ink
    Shadow place strength -> Shadow (shifted place) strength
    Slot place -> Slot (shifted place)
    Glass places -> Glass (map shifted places)
    Trace places -> Trace (map shifted places)
    Floating place from -> Floating (shifted place) (shifted <$> from)
    Line place baseline markers runs -> Line (shifted place) (baseline + down) markers [Run (at + right) style text lead | Run at style text lead <- runs]
  where
    shifted (Rectangle left top width height) = Rectangle (left + right) (top + down) width height

-- | Blocks side by side, each at its left edge.
beside :: [(Double, Block)] -> Block
beside blocks = Block{height = maximum (0 : map ((.height) . snd) blocks), items = [moved left 0 item | (left, block) <- blocks, item <- block.items]}

-- | Blocks one under another, as one.
under :: [Block] -> Block
under blocks = Block{height = sum (map (.height) blocks), items = concat (zipWith (\top block -> map (moved 0 top) block.items) (scanl (+) 0 (map (.height) blocks)) blocks)}

indented :: Double -> Block -> Block
indented by block = beside [(by, block)]

-- | How text of a size looks when nothing is said of it.
baseStyle :: Double -> Style
baseStyle size = Style{face = Prose, size, weight = Regular, italic = False, underline = False, struck = False, wet = False, ink = Foreground, ground = Nothing}

-- | How high a line in a style is: as its font has it, to a unit, so that all lines are as far apart.
lineHeight :: Fonts -> Style -> Double
lineHeight fonts style = let reach = metrics fonts style.size style in fromIntegral (round (reach.ascent + reach.descent) :: Int)

-- | Code as large as the prose around it looks: its x is as high.
coded :: Fonts -> Style -> Style
coded fonts style = code{size = style.size * height style / height code}
  where
    code = style{face = Code}
    height = (.xHeight) . metrics fonts style.size

-- | What is between columns of text of a size, and between all else that is apart: about as much as between the foot of a line and the capitals of the next.
columnGap :: Double -> Double
columnGap size = 0.47 * size

document :: Fonts -> Double -> Style -> Markdown -> [Block]
document fonts width style = laid Page{fonts, width, style, setting = Flush} . parse

-- | Text that is being typed: each of its lines, with nothing left out.
typed :: Fonts -> Double -> Double -> Text -> [Block]
typed fonts width size text = [textBlock Page{fonts, width, style, setting = Ragged} Ragged [[Span style line Nothing]] | line <- Text.splitOn "\n" text]
  where
    style = baseStyle size

-- | Haskell that is being typed, likewise.
source :: Fonts -> Double -> Double -> Text -> [Block]
source fonts width size text = [textBlock page Ragged [[Span (tokenStyle token) token.text Nothing | token <- tokens]] | tokens <- highlight text]
  where
    page = Page{fonts, width, style = coded fonts (baseStyle size), setting = Ragged}
    tokenStyle token = case token.syntax of
        Just Keyword -> page.style{weight = Bold}
        _ -> page.style

-- | What a program printed.
printed :: Fonts -> Double -> Double -> [[View.Span]] -> [Block]
printed fonts width size rows = [textBlock page Ragged [map spanOf row] | row <- rows]
  where
    page = Page{fonts, width, style = coded fonts (baseStyle size), setting = Ragged}
    spanOf View.Span{View.style = its, View.text = text} =
        let ink = maybe (if its.dim then Muted else Foreground) inkOf its.foreground
            ground = inkOf <$> its.background
            shown = page.style{weight = if its.bold then Bold else Regular, italic = its.italic, underline = its.underline, struck = its.struck}
         in Span (if its.inverse then shown{ink = fromMaybe Background ground, ground = Just ink} else shown{ink, ground}) text Nothing
    inkOf = \case
        View.Indexed index -> Indexed index
        View.RGB red green blue -> RGB red green blue

-- | A time, as wide as the widest: its hours end at the colon and its minutes begin after it, wherever that is by its own digits.
clock :: Fonts -> Double -> TimeOfDay -> [Block]
clock fonts size time = [lineOf fonts style (middle + colon + widest "012345" + widest digits) [Run (middle - widthOf hours) style hours Nothing, Run middle style ":" Nothing, Run (middle + colon) style (minutes <> "\n") Nothing]]
  where
    style = baseStyle size
    (hours, minutes) = (Text.take 2 (timeText time), Text.takeEnd 2 (timeText time))
    middle = widest "012" + widest digits
    colon = widthOf ":"
    digits = "0123456789"
    widest = maximum . map (widthOf . Text.singleton)
    widthOf text = Paragraph.naturalWidth fonts [Span style text Nothing]

timeText :: TimeOfDay -> Text
timeText time = padded time.todHour <> ":" <> padded time.todMin
  where
    padded = Text.justifyRight 2 '0' . Text.show

-- | The lines of words.
wordsIn :: Fonts -> Style -> Maybe Lead -> Body.Words -> [[Span]]
wordsIn fonts style lead = \case
    Body.Words text -> [[Span style (untabbed line) lead] | line <- Text.splitOn "\n" text]
    Body.Bold text -> wordsIn fonts style{weight = Bold} lead text
    Body.Italic text -> wordsIn fonts style{italic = True} lead text
    Body.Code text -> wordsIn fonts (coded fonts style) lead text
    Body.Quiet text -> wordsIn fonts style{weight = Thin} lead text
    Body.Wet text -> wordsIn fonts style{wet = True, weight = Regular} lead text
    Body.Link url text -> wordsIn fonts style (Just (To url)) text
    Body.Together texts -> foldr (joined . wordsIn fonts style lead) [[]] texts
  where
    joined before after = init before <> [last before <> concat (take 1 after)] <> drop 1 after

-- | Lines of words as a paragraph.
said :: Fonts -> Double -> Double -> [[Span]] -> Block
said fonts width size = textBlock Page{fonts, width, style = baseStyle size, setting = Flush} Flush

-- | At the right, each cut to a row. Of nothing, nothing.
aside :: Fonts -> Double -> Double -> [[Span]] -> [Block]
aside fonts width size lines' =
    [ block{items = map (aligned Rightward width) block.items}
    | any (any (not . Text.null . (.text))) lines'
    , let block = textBlock Page{fonts, width, style = baseStyle size, setting = Cut} Cut lines'
    ]

-- | How wide a document is with no line broken that needn't be.
naturalWidth :: Fonts -> Style -> Markdown -> Double
naturalWidth fonts style markdown = maximum (0 : [place.left + place.width | block <- laid Page{fonts, width = 1e6, style, setting = Flush} (map leftward (parse markdown)), Line{place} <- block.items])
  where
    leftward = \case
        Tree.RoledBlocks roles blocks -> Tree.RoledBlocks (map (\role -> if role == "right" then "left" else role) roles) (map leftward blocks)
        Tree.Quote blocks -> Tree.Quote (map leftward blocks)
        Tree.List marker tight items -> Tree.List marker tight (map (map leftward) items)
        block -> block

-- | The room a document is laid out in, how its text looks and how its paragraphs are set.
data Page = Page {fonts :: Fonts, width :: Double, style :: Style, setting :: Setting}

narrowed :: Double -> Page -> Page
narrowed by page = Page{fonts = page.fonts, width = max page.style.size (page.width - by), style = page.style, setting = page.setting}

laid :: Page -> [Tree.Block] -> [Block]
laid page = concatMap (blocksOf page)

blocksOf :: Page -> Tree.Block -> [Block]
blocksOf page = \case
    Tree.Paragraph inlines -> [textBlock page page.setting (linesOf page.fonts page.style inlines)]
    Tree.Heading _ inlines -> [textBlock page Ragged (linesOf page.fonts page.style{weight = Bold} inlines)]
    Tree.Quote blocks -> [block{items = Fill (Rectangle 0 0 1 block.height) Foreground : block.items} | block <- map (indented indent) (laid (narrowed indent page) blocks)]
    Tree.Code _ code -> let style = coded page.fonts page.style in [textBlock Page{fonts = page.fonts, width = page.width, style, setting = Ragged} Ragged [[Span style (untabbed line) Nothing]] | line <- Text.splitOn "\n" (Text.dropWhileEnd (== '\n') code)]
    Tree.List marker _ items -> listOf page marker items
    Tree.Table alignments header rows -> tableOf page alignments header rows
    Tree.Rule -> let gap = columnGap page.style.size in [Block (2 * gap + 1) [Fill (Rectangle 0 gap page.width 1) Foreground]]
    Tree.HTMLBlock html -> [textBlock page Ragged [[Span page.style line Nothing] | line <- Text.lines html]]
    Tree.RoledBlocks roles blocks
        | "right" `elem` roles -> [block{items = map (aligned Rightward page.width) block.items} | block <- within ragged]
        | "left" `elem` roles -> within ragged
        | "cut" `elem` roles -> within Cut
        | otherwise -> within page.setting
      where
        ragged = if "cut" `elem` roles then Cut else Ragged
        within setting = laid Page{fonts = page.fonts, width = page.width, style = roled roles page.style, setting} blocks
  where
    indent = page.style.size

-- | Tabs go to the next column of eight.
untabbed :: Text -> Text
untabbed line = case Text.splitOn "\t" line of
    first : rest -> foldl' (\before next -> before <> Text.replicate (8 - Text.length before `mod` 8) " " <> next) first rest
    [] -> ""

linesOf :: Fonts -> Style -> [Inline] -> [[Span]]
linesOf fonts style inlines = foldr join [[]] (concatMap (spansOf fonts style) inlines)
  where
    join piece lines' = case (piece, lines') of
        (Nothing, _) -> [] : lines'
        (Just span', line : rest) -> (span' : line) : rest
        (Just span', []) -> [[span']]

-- | Nothing where a line ends. Soft hyphens are left out, as one in a row says that the row was broken there.
spansOf :: Fonts -> Style -> Inline -> [Maybe Span]
spansOf fonts style = \case
    Words text -> [Just (Span style (Text.filter (/= '\xAD') text) Nothing)]
    Emphasis inner -> concatMap (spansOf fonts style{italic = True}) inner
    Strong inner -> concatMap (spansOf fonts style{weight = Bold}) inner
    Struck inner -> concatMap (spansOf fonts style{struck = True}) inner
    CodeSpan text -> [Just (Span (coded fonts style) text Nothing)]
    Link{url, content} -> map (fmap \Span{style = within, text} -> Span within text (Just (To url))) (concatMap (spansOf fonts style) content)
    Embed{content} -> concatMap (spansOf fonts style) content
    HTML text -> [Just (Span style text Nothing)]
    Roled roles inner -> concatMap (spansOf fonts (roled roles style)) inner
    SoftBreak -> [Just (Span style " " Nothing)]
    LineBreak -> [Nothing]

-- | What is of less weight than the text around it has the role @quiet@.
roled :: [Text] -> Style -> Style
roled roles style
    | "quiet" `elem` roles = style{weight = Thin}
    | otherwise = style

-- | Lines as one block. Each ends with a line break.
textBlock :: Page -> Setting -> [[Span]] -> Block
textBlock page setting lines' = under (concatMap rowsOf lines')
  where
    rowsOf line = let rows = set page.fonts setting page.width line in zipWith (rowOf line) rows [length rows, length rows - 1 ..]
    rowOf line row left =
        let ending = if left == 1 then [Run row.extent (maybe page.style (.style) (listToMaybe (reverse line))) "\n" Nothing] else []
         in lineOf page.fonts page.style row.extent (row.runs <> ending)

-- | One line, as wide as given.
lineOf :: Fonts -> Style -> Double -> [Run] -> Block
lineOf fonts style width runs = Block high [Line (Rectangle 0 0 width high) baseline 0 runs]
  where
    high = lineHeight fonts style
    reach = metrics fonts style.size style
    baseline = (high - reach.ascent - reach.descent) / 2 + reach.ascent

-- | A marker is in the room that the widest one takes, and is of the first line of its item.
listOf :: Page -> Marker -> [[Tree.Block]] -> [Block]
listOf page marker items = concat (zipWith itemOf markers items)
  where
    markers = case marker of
        Bullet -> map (const "•") items
        Numbered first -> [Text.show number <> "." | number <- take (length items) [first ..]]
    widthOf text = Paragraph.naturalWidth page.fonts [Span page.style text Nothing]
    room = maximum (0 : map widthOf markers)
    indent = room + page.style.size / 2
    itemOf text blocks = case map (indented indent) (laid inner blocks) of
        [] -> [marked text (textBlock page Ragged [[]])]
        first : rest -> marked text first : rest
    inner = narrowed indent page
    marked text block = case block.items of
        Line place baseline marks runs : more -> block{items = Line place baseline (marks + 1) (Run (room - widthOf text) page.style (text <> " ") Nothing : runs) : more}
        _ -> block

tableOf :: Page -> [Alignment] -> [[Inline]] -> [[[Inline]]] -> [Block]
tableOf page alignments header rows = map rowOf cells
  where
    gap = columnGap page.style.size
    cells = [map (linesOf page.fonts page.style{weight = Bold}) header | not (all null header)] <> map (map (linesOf page.fonts page.style)) rows
    columns = transpose cells
    natural column = maximum (0 : map (Paragraph.naturalWidth page.fonts) (concat column))
    longest column = maximum (0 : [Paragraph.naturalWidth page.fonts [Span style word Nothing] | cell <- column, line <- cell, Span{style, text} <- line, word <- Text.words text])
    widths = shares (page.width - gap * fromIntegral (length columns - 1)) (map longest columns) (map natural columns)
    lefts = scanl (\left width -> left + width + gap) 0 widths
    rowOf row = beside (zipWith4 cellOf (alignments <> repeat Natural) lefts widths row)
    cellOf alignment left width cell =
        let block = textBlock Page{fonts = page.fonts, width, style = page.style, setting = Ragged} Ragged cell
         in (left, block{items = map (aligned alignment width) block.items})

-- | A line at its side of a width.
aligned :: Alignment -> Double -> Item -> Item
aligned alignment width item = case (alignment, item) of
    (Rightward, Line{place}) -> moved (width - place.width) 0 item
    (Centred, Line{place}) -> moved ((width - place.width) / 2) 0 item
    _ -> item

-- | How wide things side by side are in a width, given the least and the most that each has a use for: as wide as they can use if there is room, and else no wider than some width that is the same for all, but none below its least unless all the least don't fit.
shares :: Double -> [Double] -> [Double] -> [Double]
shares width least most
    | sum most <= width = most
    | sum least >= width = levelled (repeat 0) least
    | otherwise = levelled least most
  where
    levelled floors tops = at (level (40 :: Int) 0 width)
      where
        at limit = zipWith (\low high -> max low (min limit high)) floors tops
        -- the greatest that fits, by halves
        level steps low high
            | steps == 0 = low
            | sum (at middle) <= width = level (steps - 1) middle high
            | otherwise = level (steps - 1) low middle
          where
            middle = (low + high) / 2
