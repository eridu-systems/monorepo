-- | Markdown, as Discord and the agent write it, as the lines a text shows: its marks are gone, only what they did is left, as styles, hanging indents, quote bars and the columns of tables. Discord's own markup is gone too: a mention is its `@` and the id, a channel its `#` and the id, an emoji its name between colons.
module Hekhal.Internal.Markdown (
    Emphasis (..),
    How (..),
    Prefix (..),
    TableCells (..),
    Piece (..),
    pieces,
) where

import CMarkGFM (
    CMarkExtension,
    ListAttributes (..),
    ListType (..),
    Node (..),
    NodeType (..),
    commonmarkToNode,
    extAutolink,
    extStrikethrough,
    extTable,
 )
import Data.Char (isDigit)
import Data.List (groupBy)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as Text
import Hekhal.Internal.Highlight (Syntax)
import Hekhal.View (Style)
import Replumb.Entry (Kind)

-- | How a span of a text is set: markdown's emphasis, what a token of Haskell is, the kind of path, or the colours a program wrote it in.
data Emphasis = Plain | Strong | Emphasised | StrongEmphasised | Code | Highlighted Syntax | Coloured Kind | Painted Style
    deriving (Eq, Show)

-- | How a line is laid out in rows.
data How
    = -- | Prose: set flush to both edges.
      Justify
    | -- | Headings and code: only wrapped.
      Wrap
    | -- | A line across the width.
      Rule
    | -- | A row of a table, the first row of which is its header.
      TableRow TableCells Int
    | -- | Text that is one row, cut where it does not fit.
      Cut
    | -- | A picture, by the name the app knows it by, which has this many rows to itself; the text of its line is its description.
      ImageBox Text Int

-- | The cells of the rows of a table, which are laid out in columns of widths that fit the width, and which columns are set flush to both edges (those that aren't listed are wrapped only).
data TableCells = TableCells [[Text]] [Bool]

-- | What goes before the first row of a line, and before each of the rest: quote bars, list markers and the room they take.
data Prefix = Prefix {first :: Text, rest :: Text}

-- | A line of what is shown: its text, which the selection and the motions are of, the emphasis of each of its columns, and how it is laid out.
data Piece = Piece {text :: Text, emphasisAt :: Int -> Emphasis, how :: How, prefix :: Prefix}

-- | The lines the markdown shows, with a blank line between its blocks.
pieces :: Text -> [Piece]
pieces source = case commonmarkToNode [] extensions (discordQuotes source) of
    Node _ _ children -> spaced (map block children)

extensions :: [CMarkExtension]
extensions = [extStrikethrough, extTable, extAutolink]

discordQuotes :: Text -> Text
discordQuotes = Text.unlines . go . Text.lines
  where
    go [] = []
    go (current : rest)
        | Just quoted <- Text.stripPrefix ">>> " current = map ("> " <>) (quoted : rest)
        | ">" `Text.isPrefixOf` current && not ("> " `Text.isPrefixOf` current) = ("\\" <> current) : go rest
        | otherwise = current : go rest

none :: Prefix
none = Prefix "" ""

spaced :: [[Piece]] -> [Piece]
spaced = go
  where
    go [] = []
    go (block' : rest) = case (block', go rest) of
        ([], more) -> more
        (lines', []) -> lines'
        (lines', more) -> lines' <> [Piece "" (const Plain) Wrap none] <> more

hung :: Text -> Text -> Bool -> [Piece] -> [Piece]
hung firstPrefix restPrefix everyLine = zipWith put [0 :: Int ..]
  where
    put i p
        | i == 0 = p{prefix = Prefix (firstPrefix <> p.prefix.first) (restPrefix <> p.prefix.rest)}
        | everyLine = p{prefix = Prefix (firstPrefix <> p.prefix.first) (restPrefix <> p.prefix.rest)}
        | otherwise = p{prefix = Prefix (restPrefix <> p.prefix.first) (restPrefix <> p.prefix.rest)}

block :: Node -> [Piece]
block (Node _ kind children) = case kind of
    PARAGRAPH | [Node _ (IMAGE url _) described] <- filter notBreak children -> [(line (ImageBox url imageRows) (inlines Plain described)){text = ""}]
    PARAGRAPH -> map (\runs -> line Justify runs) (splitLines (inlines Plain children))
    HEADING _ -> map (\runs -> line Wrap runs) (splitLines (inlines Strong children))
    BLOCK_QUOTE -> hung "│ " "│ " True (spaced (map block children))
    CODE_BLOCK _ source -> [line Wrap [(Code, l)] | l <- Text.lines (Text.dropWhileEnd (== '\n') source)]
    HTML_BLOCK html -> [line Wrap [(Plain, l)] | l <- Text.lines (Text.dropWhileEnd (== '\n') html)]
    THEMATIC_BREAK -> [Piece "" (const Plain) Rule none]
    LIST attributes -> listOf attributes children
    TABLE _ -> tableOf children
    _ -> spaced (map block children)

imageRows :: Int
imageRows = 12

notBreak :: Node -> Bool
notBreak (Node _ kind _) = case kind of
    SOFTBREAK -> False
    LINEBREAK -> False
    _ -> True

line :: How -> [(Emphasis, Text)] -> Piece
line how runs = Piece (Text.concat (map snd runs)) (emphasisOfRuns runs) how none

emphasisOfRuns :: [(Emphasis, Text)] -> Int -> Emphasis
emphasisOfRuns runs = go [(e, Text.length t) | (e, t) <- runs]
  where
    go [] _ = Plain
    go ((e, n) : rest) k = if k < n then e else go rest (k - n)

listOf :: ListAttributes -> [Node] -> [Piece]
listOf attributes items = (if listTight attributes then concat else spaced) (zipWith item markers items)
  where
    markers = case listType attributes of
        BULLET_LIST -> repeat "- "
        ORDERED_LIST -> [Text.pack (show n) <> ". " | n <- [listStart attributes ..]]
    markerWidth = maximum (0 : map Text.length (take (length items) markers))
    item marker (Node _ _ children) = hung (marker <> Text.replicate (markerWidth - Text.length marker) " ") (Text.replicate markerWidth " ") False ((if listTight attributes then concat else spaced) (map block children))

tableOf :: [Node] -> [Piece]
tableOf rows = [Piece (Text.unwords (map (Text.concat . map snd) cells)) (emphasisOfRuns (joined cells)) (TableRow (TableCells (map (map (Text.concat . map snd)) cellRuns) []) i) none | (i, cells) <- zip [0 ..] cellRuns]
  where
    cellRuns = [[inlines (if i == 0 then Strong else Plain) cell | Node _ _ cell <- cells] | (i, Node _ _ cells) <- zip [0 :: Int ..] rows]
    joined cells = foldr1' (\a b -> a <> [(Plain, " ")] <> b) cells
    foldr1' f xs = if null xs then [] else foldr1 f xs

inlines :: Emphasis -> [Node] -> [(Emphasis, Text)]
inlines emphasis = discord . merge . concatMap inline
  where
    inline (Node _ kind children) = case kind of
        TEXT t -> [(emphasis, t)]
        CODE t -> [(Code, t)]
        HTML_INLINE t -> [(emphasis, t)]
        SOFTBREAK -> [(emphasis, "\n")]
        LINEBREAK -> [(emphasis, "\n")]
        EMPH -> inlines (emphasised emphasis) children
        STRONG -> inlines (strong emphasis) children
        IMAGE _ _ -> [(emphasis, "[image]")]
        _ -> inlines emphasis children
    strong = \case
        Emphasised -> StrongEmphasised
        Code -> Code
        StrongEmphasised -> StrongEmphasised
        _ -> Strong
    emphasised = \case
        Strong -> StrongEmphasised
        Code -> Code
        StrongEmphasised -> StrongEmphasised
        _ -> Emphasised

merge :: [(Emphasis, Text)] -> [(Emphasis, Text)]
merge = concatMap (\group -> [(emphasis, Text.concat (map snd group)) | (emphasis, _) : _ <- [group]]) . groupBy (\a b -> fst a == fst b)

discord :: [(Emphasis, Text)] -> [(Emphasis, Text)]
discord = concatMap \(emphasis, text) -> if emphasis == Code then [(emphasis, text)] else go emphasis text
  where
    go emphasis text = case Text.breakOn "<" text of
        (before, "") -> [(emphasis, before) | not (Text.null before)]
        (before, rest) -> case token (Text.drop 1 rest) of
            Just (shown, after) -> [(emphasis, before) | not (Text.null before)] <> [(Strong, shown)] <> go emphasis after
            Nothing -> [(emphasis, before <> "<")] <> go emphasis (Text.drop 1 rest)
    token t = case Text.unpack (Text.take 1 t) of
        "@" -> sigil "@" (Text.dropWhile (`elem` ['!', '&']) (Text.drop 1 t))
        "#" -> sigil "#" (Text.drop 1 t)
        _ -> emoji (fromMaybe t (Text.stripPrefix "a" t))
    sigil mark t =
        let (digits, after) = Text.span isDigit t
         in case Text.uncons after of
                Just ('>', remaining) | not (Text.null digits) -> Just (mark <> digits, remaining)
                _ -> Nothing
    emoji t = case Text.uncons t of
        Just (':', named) ->
            let (name, afterName) = Text.break (== ':') named
                (digits, after) = Text.span isDigit (Text.drop 1 afterName)
             in case (Text.uncons afterName, Text.uncons after) of
                    (Just (':', _), Just ('>', remaining)) | not (Text.null name), not (Text.null digits), Text.all (/= ' ') name -> Just (":" <> name <> ":", remaining)
                    _ -> Nothing
        _ -> Nothing

splitLines :: [(Emphasis, Text)] -> [[(Emphasis, Text)]]
splitLines = reverse . map reverse . foldl step [[]]
  where
    step lines' (emphasis, text) = case (lines', Text.splitOn "\n" text) of
        (current : done, segment : more) -> foldl (\acc next -> [(emphasis, next)] : acc) (((emphasis, segment) : current) : done) more
        _ -> lines'
