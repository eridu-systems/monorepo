-- | Reading Markdown with commonmark, whose parser gives what it reads to a type of ours: the tree, or where the escapes are.
module Dub.Internal.Parse (
    Block (..),
    Inline (..),
    Marker (..),
    Alignment (..),
    parse,
    address,
    unescaped,
) where

import Commonmark qualified
import Commonmark.Extensions qualified as Extensions
import Commonmark.Inlines (InlineParser)
import Commonmark.Syntax (SyntaxSpec (..))
import Commonmark.TokParsers (anyTok, hasType, satisfyTok, satisfyWord, symbol)
import Commonmark.Tokens (Tok (..), TokType (..), untokenize)
import Data.Char qualified as Char
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Dub.Internal.Markdown (Markdown (..))
import Text.Parsec qualified as Parsec
import Text.Parsec.Pos qualified as Position

-- | A block. A list is tight if there are no blank lines between its items. 'Roles' are the classes given to the block before them, as @{.right}@ above a paragraph.
data Block
    = Paragraph [Inline]
    | Heading Int [Inline]
    | Quote [Block]
    | -- | Of a language, which may be empty.
      Code Text Text
    | List {marker :: Marker, tight :: Bool, items :: [[Block]]}
    | Table {alignments :: [Alignment], header :: [[Inline]], rows :: [[[Inline]]]}
    | Rule
    | HTMLBlock Text
    | RoledBlocks [Text] [Block]
    deriving (Eq, Show)

-- | A bullet, or the number that the first item has.
data Marker = Bullet | Numbered Int
    deriving (Eq, Show)

data Alignment = Natural | Leftward | Centred | Rightward
    deriving (Eq, Show)

-- | A part of a paragraph. 'Embed' is of a URL and what describes it, which for a file is "Dub.File"'s @file:@ URL and the file's name.
data Inline
    = Words Text
    | Emphasis [Inline]
    | Strong [Inline]
    | Struck [Inline]
    | CodeSpan Text
    | Link {url :: Text, content :: [Inline]}
    | Embed {url :: Text, content :: [Inline]}
    | HTML Text
    | Roled [Text] [Inline]
    | -- | Where the source has a line's end that isn't a break.
      SoftBreak
    | LineBreak
    deriving (Eq, Show)

-- | The blocks of the Markdown. All text is some Markdown, so there is nothing to fail.
parse :: Markdown -> [Block]
parse (Markdown text) = either (const [Paragraph [Words text]]) (\(Blocks blocks) -> blocks) (parsed text)

parsed :: (Commonmark.IsBlock inline block, Commonmark.IsInline inline, Extensions.HasStrikethrough inline, Extensions.HasSpan inline, Extensions.HasPipeTable inline block) => Text -> Either Commonmark.ParseError block
parsed = runIdentity . Commonmark.commonmarkWith syntax ""
  where
    syntax = Extensions.attributesSpec <> Extensions.bracketedSpanSpec <> Extensions.strikethroughSpec <> Extensions.pipeTableSpec <> bareAddresses <> Commonmark.defaultSyntaxSpec

-- | A URL with nothing around it, as a link. The extensions' own takes a backslash into the URL, so that text with an escape in it wouldn't read as itself.
bareAddresses :: (Monad monad, Commonmark.IsBlock inline block, Commonmark.IsInline inline) => SyntaxSpec monad inline block
bareAddresses = mempty{syntaxInlineParsers = [Parsec.try bareAddress]}

bareAddress :: (Monad monad, Commonmark.IsInline inline) => InlineParser monad inline
bareAddress = do
    scheme <- (:) <$> satisfyWord (`elem` ["http", "https"]) <*> traverse symbol [':', '/', '/']
    _ <- Parsec.lookAhead (satisfyTok (hasType WordChars))
    run <- untokenize <$> Parsec.lookAhead (Parsec.many (satisfyTok (inAddress . tokType)))
    let rest = address run
    -- what 'address' leaves out is symbols, each a token of its own
    text <- untokenize <$> consumed (Text.length rest)
    let url = untokenize scheme <> text
    pure (Commonmark.link url "" (Commonmark.str url))
  where
    consumed size
        | size <= 0 = pure []
        | otherwise = anyTok >>= \token -> (token :) <$> consumed (size - Text.length (tokContents token))
    inAddress = \case
        WordChars -> True
        Symbol character -> character `notElem` ("\\<>`|[]{}" :: String)
        _ -> False

-- | A URL's text without the punctuation at its end that is the sentence's, a closing parenthesis only if the URL doesn't open it.
address :: Text -> Text
address text = case Text.unsnoc text of
    Just (before, last')
        | last' `elem` ("?!.,:;*_~'\"" :: String) -> address before
        | last' == ')' && Text.count ")" text > Text.count "(" text -> address before
    _ -> text

-- | What the parser gives, piece by piece, each joined to the end of what is before it.
newtype Inlines = Inlines (Seq Inline)
    deriving newtype (Show, Semigroup, Monoid)

one :: Inline -> Inlines
one = Inlines . Seq.singleton

-- | The pieces, with the words and spaces that the parser gives apart in one.
joined :: Inlines -> [Inline]
joined (Inlines pieces) = go (toList pieces)
  where
    go rest = case span isWords rest of
        ([], []) -> []
        ([], inline : after) -> inline : go after
        (run, after) -> Words (Text.concat [text | Words text <- run]) : go after
    isWords = \case
        Words _ -> True
        _ -> False

newtype Blocks = Blocks [Block]
    deriving newtype (Show, Semigroup, Monoid)

instance Commonmark.Rangeable Inlines where
    ranged _ = id

instance Commonmark.Rangeable Blocks where
    ranged _ = id

classes :: Commonmark.Attributes -> [Text]
classes attributes = [value | ("class", value) <- attributes]

instance Commonmark.HasAttributes Inlines where
    addAttributes = Extensions.spanWith

instance Commonmark.HasAttributes Blocks where
    addAttributes attributes (Blocks blocks) = Blocks case classes attributes of
        [] -> blocks
        roles -> [RoledBlocks roles blocks]

instance Extensions.HasSpan Inlines where
    spanWith attributes inlines = case classes attributes of
        [] -> inlines
        roles -> one (Roled roles (joined inlines))

instance Extensions.HasStrikethrough Inlines where
    strikethrough = one . Struck . joined

instance Commonmark.IsInline Inlines where
    lineBreak = one LineBreak
    softBreak = one SoftBreak
    str = one . Words
    entity = one . Words
    escapedChar = one . Words . Text.singleton
    emph = one . Emphasis . joined
    strong = one . Strong . joined
    link url _ inlines = one Link{url, content = unlinked (joined inlines)}
    image url _ inlines = one Embed{url, content = joined inlines}
    code = one . CodeSpan
    rawInline _ = one . HTML

-- | A link's text has no links in it, bare URLs among them.
unlinked :: [Inline] -> [Inline]
unlinked =
    joined . foldMap \case
        Link{content} -> Inlines (Seq.fromList content)
        Emphasis inlines -> one (Emphasis (unlinked inlines))
        Strong inlines -> one (Strong (unlinked inlines))
        Struck inlines -> one (Struck (unlinked inlines))
        Roled roles inlines -> one (Roled roles (unlinked inlines))
        inline -> one inline

instance Commonmark.IsBlock Inlines Blocks where
    paragraph inlines = Blocks [Paragraph (joined inlines)]
    plain inlines = Blocks [Paragraph (joined inlines)]
    thematicBreak = Blocks [Rule]
    blockQuote (Blocks blocks) = Blocks [Quote blocks]
    codeBlock language text = Blocks [Code language text]
    heading level inlines = Blocks [Heading level (joined inlines)]
    rawBlock _ text = Blocks [HTMLBlock text]
    referenceLinkDefinition _ _ = mempty
    list kind spacing items = Blocks [List{marker, tight = spacing == Commonmark.TightList, items = [blocks | Blocks blocks <- items]}]
      where
        marker = case kind of
            Commonmark.BulletList _ -> Bullet
            Commonmark.OrderedList number _ _ -> Numbered number

instance Extensions.HasPipeTable Inlines Blocks where
    pipeTable alignments header rows = Blocks [Table{alignments = map alignment alignments, header = map joined header, rows = map (map joined) rows}]
      where
        alignment = \case
            Extensions.DefaultAlignedCol -> Natural
            Extensions.LeftAlignedCol -> Leftward
            Extensions.CenterAlignedCol -> Centred
            Extensions.RightAlignedCol -> Rightward

-- | The source without the backslashes that escape a character in it and the angle brackets around URLs, the rest of it as it was.
unescaped :: Text -> Text
unescaped text = case parsed (Text.map standIn text) of
    Left _ -> text
    Right (Escapes marks) -> removed (Set.fromList (concatMap places (toList marks))) (1, 1) text
  where
    places = \case
        Backslash (Just place) -> [place]
        Address (Just (from, (row, column))) | Set.member from opening -> [from, (row, column - 1)]
        _ -> []
    opening = Set.fromList [place | (place, '<') <- placed (1, 1) (Text.unpack text)]
    removed leaving start = Text.pack . map snd . filter ((`Set.notMember` leaving) . fst) . placed start . Text.unpack

-- | The parser composes what it reads (NFC), so its columns are those of the text only if there is nothing to compose: a character like it in all that Markdown asks, in place of each beyond ASCII.
standIn :: Char -> Char
standIn character
    | Char.isAscii character = character
    | Char.isAlphaNum character || Char.isMark character = 'ß'
    | Char.isSpace character = '\160'
    | Char.isSymbol character = '¢'
    | otherwise = '¡'

-- | Each character with its line and column, as the parser counts them.
placed :: (Int, Int) -> String -> [((Int, Int), Char)]
placed _ [] = []
placed place@(row, column) (character : rest) = (place, character) : placed next rest
  where
    next = case character of
        '\n' -> (row + 1, 1)
        '\r' | take 1 rest /= "\n" -> (row + 1, 1)
        '\t' -> (row, column + 4 - (column - 1) `mod` 4)
        _ -> (row, column + 1)

newtype Escapes = Escapes (Seq Mark)
    deriving newtype (Show, Semigroup, Monoid)

-- | An escaped character, and a link that may be a URL in angle brackets, with where it is, which the parser says of it right after it gives it.
data Mark = Backslash (Maybe (Int, Int)) | Address (Maybe ((Int, Int), (Int, Int)))
    deriving (Show)

instance Commonmark.Rangeable Escapes where
    ranged (Commonmark.SourceRange ranges) (Escapes marks) = case ranges of
        (from, _) : _ -> Escapes (fmap (marked (place from) (place (snd (last ranges)))) marks)
        [] -> Escapes marks
      where
        place position = (Position.sourceLine position, Position.sourceColumn position)
        marked from to = \case
            Backslash Nothing -> Backslash (Just from)
            Address Nothing -> Address (Just (from, to))
            mark -> mark

instance Commonmark.HasAttributes Escapes where
    addAttributes _ = id

instance Extensions.HasSpan Escapes where
    spanWith _ = id

instance Extensions.HasStrikethrough Escapes where
    strikethrough = id

instance Commonmark.IsInline Escapes where
    lineBreak = mempty
    softBreak = mempty
    str _ = mempty
    entity _ = mempty
    escapedChar _ = Escapes (Seq.singleton (Backslash Nothing))
    emph = id
    strong = id
    link _ _ (Escapes marks) = Escapes (Address Nothing Seq.<| marks)
    image _ _ = id
    code _ = mempty
    rawInline _ _ = mempty

instance Commonmark.IsBlock Escapes Escapes where
    paragraph = id
    plain = id
    thematicBreak = mempty
    blockQuote = id
    codeBlock _ _ = mempty
    heading _ = id
    rawBlock _ _ = mempty
    referenceLinkDefinition _ _ = mempty
    list _ _ = mconcat

instance Extensions.HasPipeTable Escapes Escapes where
    pipeTable _ header rows = mconcat (header <> concat rows)
