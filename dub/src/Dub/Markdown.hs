{-# LANGUAGE Trustworthy #-}

-- | Text as it is kept and sent: CommonMark, with tables, @~~struck~~@ text, bare URLs as links, and attributes that say at which side a paragraph is, @{.right}@ or @{.left}@ on the line above it, or that it is of less weight, @{.quiet}@ there or @[some words]{.quiet}@. "Dub.Markdown.Tree" is what a layout reads of it.
--
-- A string literal is Markdown as it stands; text from anywhere else goes through 'literal' or 'verbatim'.
--
-- > "sent by " <> link (literal name) ("agent:" <> id) <> " at " <> literal time
module Dub.Markdown (
    Markdown (..),
    literal,
    verbatim,
    blocks,
    link,
    embed,
    plainText,
) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Dub.File (File (..), fileURL)
import Dub.Internal.Markdown (Markdown (..))
import Dub.Internal.Parse (address, unescaped)
import Dub.Markdown.Tree qualified as Tree

-- | Text that reads as itself, inside a paragraph or as one: what would be markup is escaped, and lines stay lines. White space at the ends of a line isn't kept; 'verbatim' keeps it.
literal :: Text -> Markdown
literal = Markdown . Text.intercalate "\n" . broken . map (startOfLine . insideLine . outerSpace) . Text.lines . Text.replace "\r" "\n" . Text.replace "\r\n" "\n"
  where
    -- two spaces before a line's end break the line there, in CommonMark and unseen in Discord, which shows the other way, a backslash
    broken = \case
        line : next : rest
            | Text.null line || Text.null next -> line : broken (next : rest)
            | otherwise -> (Text.stripEnd line <> "  ") : broken (next : rest)
        rest -> rest
    outerSpace line
        | Text.all Char.isSpace line = if Text.null line then "" else " "
        | otherwise = (if Char.isSpace (Text.head line) then " " else "") <> Text.strip line <> (if Char.isSpace (Text.last line) then " " else "")

-- | What is markup wherever it stands, escaped. The text on either side isn't known, so what is markup next to some text counts.
insideLine :: Text -> Text
insideLine = Text.concat . go Nothing
  where
    go before rest
        | Just (url, after) <- addressAt rest = written url : go (Just (Text.last url)) after
        | Just (character, after) <- Text.uncons rest = one before character (maybe after (written . fst) (addressAt after)) : go (Just character) after
        | otherwise = []
    -- an escape would cut a URL
    written url = if escaped url == url then url else "<" <> url <> ">"
    -- up to a bar, which ends a table's cell even in angle brackets, or a square bracket, which may end the name of a definition even in them
    addressAt rest
        | any (`Text.isPrefixOf` rest) ["http://", "https://"]
        , url <- address (Text.takeWhile (\character -> not (Char.isSpace character || Char.isControl character || character `elem` ("<>|[]" :: String))) rest)
        , startsWith Char.isAlphaNum (Text.drop 3 (Text.dropWhile (/= ':') url)) =
            Just (url, Text.drop (Text.length url) rest)
        | otherwise = Nothing
    escaped text = Text.concat (zipWith3 one (Nothing : map Just (Text.unpack text)) (Text.unpack text) (drop 1 (Text.tails text)))
    one before character after
        | markup before character after = Text.pack ['\\', character]
        | otherwise = Text.singleton character
    markup before character after = case character of
        '_' -> not (maybe False Char.isAlphaNum before && startsWith Char.isAlphaNum after)
        '\\' -> Text.null after || startsWith isPunctuation after
        '&' -> let end = Text.dropWhile (\next -> Char.isAlphaNum next || next == '#') after in Text.null end || ";" `Text.isPrefixOf` end
        '<' -> not (startsWith Char.isSpace after)
        '!' -> Text.null after
        _ -> character `elem` ("*`[]~|{" :: String)
    startsWith condition = maybe False (condition . fst) . Text.uncons
    isPunctuation character = Char.isAscii character && (Char.isPunctuation character || Char.isSymbol character)

-- | What is markup at the start of a line, escaped.
startOfLine :: Text -> Text
startOfLine line = case Text.uncons text of
    Just (first, rest)
        | first `elem` ("#>=" :: String) -> escapedAt 0
        | first `elem` ("-+" :: String) && maybe True (not . Char.isAlphaNum . fst) (Text.uncons rest) -> escapedAt 0
        | Char.isDigit first
        , (digits, after) <- Text.span Char.isDigit text
        , Just (delimiter, end) <- Text.uncons after
        , delimiter `elem` (".)" :: String)
        , Text.null end || Char.isSpace (Text.head end) ->
            escapedAt (Text.length digits)
    _ -> line
  where
    (space, text) = Text.span Char.isSpace line
    escapedAt index = let (before, after) = Text.splitAt index text in space <> before <> "\\" <> after

-- | Text kept as it is, white space and all, as a code block.
verbatim :: Text -> Markdown
verbatim text = Markdown (fence <> "\n" <> text <> (if Text.null text || "\n" `Text.isSuffixOf` text then "" else "\n") <> fence)
  where
    fence = Text.replicate (max 3 (1 + maximum (0 : map Text.length (filter ("`" `Text.isPrefixOf`) (Text.group text))))) "`"

-- | One after another, a blank line between them, without the empty ones.
blocks :: [Markdown] -> Markdown
blocks each = Markdown (Text.intercalate "\n\n" [text | Markdown text <- each, not (Text.null text)])

-- | A link of the text to a URL.
link :: Markdown -> Text -> Markdown
link (Markdown text) url = Markdown ("[" <> text <> "](" <> Text.concatMap encoded url <> ")")
  where
    encoded character
        | character `elem` ("()<>\\" :: String) || character <= ' ' = "%" <> Text.justifyRight 2 '0' (Text.toUpper (hexadecimal (Char.ord character)))
        | otherwise = Text.singleton character
    hexadecimal value
        | value < 16 = Text.singleton (Char.intToDigit value)
        | otherwise = hexadecimal (value `div` 16) <> Text.singleton (Char.intToDigit (value `mod` 16))

-- | The file itself, of any type, where the text has it.
embed :: File -> Markdown
embed file = "!" <> link (literal (Text.unwords (Text.words file.name))) (fileURL file.hash)

-- | What a reader without a renderer gets, such as a model or a copy: the Markdown with its escapes undone and nothing else changed, or, if it is one code block, what is in the block.
plainText :: Markdown -> Text
plainText markdown@(Markdown text) = case Tree.parse markdown of
    -- the lines of the source, as the tree has their accents composed
    [Tree.Code _ _] | fence : rest <- Text.lines text, "```" `Text.isPrefixOf` fence, Just (code, end) <- List.unsnoc rest, "```" `Text.isPrefixOf` end -> Text.intercalate "\n" code
    _ -> unescaped text
