-- | What a program's output looks like on a terminal that has no screen. It is lines, where a carriage return starts the line again over what it wrote (as the progress of git does), and where colours and a few other escape sequences are understood and the rest dropped. The output of a streamed command is written to a `Stream` as it comes, and a `Stream` is shown as text whose lines carry their own colours (`render`), which `Hekhal.Text`'s `Ansi` flow draws.
module Hekhal.Internal.Terminal.Stream (
    Stream,
    empty,
    write,
    render,
    spans,
    lineOf,
) where

import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)

import Hekhal.View (Color (..), Span (Span), Style (..), plainStyle)

data Glyph = Glyph Char Style

-- | The first and the last lines written so far (a program that writes gigabytes keeps `keptLines` of each, and how many lines lie between), the one being written (up to `maxColumns` of it) with where its cursor is, the colours that the next character is written in, and the start of an escape sequence that the last write ended in the middle of.
data Stream = Stream {first :: Seq (Seq Glyph), last :: Seq (Seq Glyph), dropped :: Int, line :: Seq Glyph, column :: Int, style :: Style, unfinished :: Text}

-- | A stream nothing was written to.
empty :: Stream
empty = Stream Seq.empty Seq.empty 0 Seq.empty 0 plainStyle ""

keptLines :: Int
keptLines = 1000

maxColumns :: Int
maxColumns = 10000

endLine :: Stream -> Stream
endLine current
    | Seq.length current.first < keptLines = current{first = current.first |> current.line, line = Seq.empty, column = 0}
    | Seq.length current.last < keptLines = current{last = current.last |> current.line, line = Seq.empty, column = 0}
    | otherwise = current{last = Seq.drop 1 current.last |> current.line, dropped = current.dropped + 1, line = Seq.empty, column = 0}

-- | The stream after the text is written to it. A line feed ends the line and starts the next at its first column, a carriage return goes to the first column, a backspace back one, and a tab to the next multiple of eight; `ESC [ m` sets colours and `ESC [ K` erases in the line; any other control character or escape sequence is dropped.
write :: Text -> Stream -> Stream
write text stream = go (Text.unpack (stream.unfinished <> text)) stream{unfinished = ""}
  where
    go input current = case input of
        [] -> current
        '\n' : rest -> go rest (endLine current)
        '\r' : rest -> go rest current{column = 0}
        '\b' : rest -> go rest current{column = max 0 (current.column - 1)}
        '\t' : rest -> go rest (foldl (\now _ -> put ' ' now) current [1 .. 8 - current.column `mod` 8])
        '\ESC' : rest -> case escape rest of
            Finished sequence' after -> go after (applied sequence' current)
            Unfinished -> current{unfinished = Text.pack input}
        character : rest
            | character < ' ' || character == '\DEL' -> go rest current
            | otherwise -> go rest (put character current)

put :: Char -> Stream -> Stream
put character current
    | current.column >= maxColumns = current{column = current.column + 1}
    | otherwise = current{line = place (Glyph character current.style) current.column current.line, column = current.column + 1}

place :: Glyph -> Int -> Seq Glyph -> Seq Glyph
place glyph column glyphs
    | column < Seq.length glyphs = Seq.update column glyph glyphs
    | otherwise = glyphs <> Seq.replicate (column - Seq.length glyphs) (Glyph ' ' plainStyle) |> glyph

data Escape = Finished (Char, [Int]) String | Unfinished

escape :: String -> Escape
escape input = case input of
    [] -> Unfinished
    '[' : rest -> case span (\c -> c >= ' ' && c <= '?') rest of
        (parameters, final : after) | final >= '@' && final <= '~' -> Finished (final, numbers (filter (>= '0') parameters)) after
        (_, []) -> Unfinished
        (_, _ : after) -> Finished (' ', []) after
    ']' : rest -> operatingSystemCommand rest
    designation : _ : rest | designation `elem` ("()*+" :: String) -> Finished (' ', []) rest
    _ : rest -> Finished (' ', []) rest
  where
    operatingSystemCommand rest = case rest of
        '\a' : after -> Finished (' ', []) after
        '\ESC' : '\\' : after -> Finished (' ', []) after
        _ : after -> operatingSystemCommand after
        [] -> Unfinished

numbers :: String -> [Int]
numbers parameters = map number (splitAt' parameters)
  where
    splitAt' text = case break (`elem` (";:" :: String)) text of
        (first, _ : rest) -> first : splitAt' rest
        (first, []) -> [first]
    number digits = fromMaybe 0 (readDigits digits)
    readDigits digits = if not (null digits) && all (\c -> c >= '0' && c <= '9') digits then Just (read digits) else Nothing

applied :: (Char, [Int]) -> Stream -> Stream
applied (final, parameters) current = case final of
    'm' -> current{style = foldSGR parameters current.style}
    'K' -> case parameters of
        [1] -> current{line = Seq.mapWithIndex (\i glyph -> if i <= current.column then Glyph ' ' plainStyle else glyph) current.line}
        [2] -> current{line = Seq.empty}
        _ -> current{line = Seq.take current.column current.line}
    _ -> current

foldSGR :: [Int] -> Style -> Style
foldSGR parameters style = case parameters of
    [] -> style
    0 : rest -> foldSGR rest plainStyle
    1 : rest -> foldSGR rest style{bold = True}
    2 : rest -> foldSGR rest style{dim = True}
    3 : rest -> foldSGR rest style{italic = True}
    4 : rest -> foldSGR rest style{underline = True}
    7 : rest -> foldSGR rest style{inverse = True}
    9 : rest -> foldSGR rest style{struck = True}
    22 : rest -> foldSGR rest style{bold = False, dim = False}
    23 : rest -> foldSGR rest style{italic = False}
    24 : rest -> foldSGR rest style{underline = False}
    27 : rest -> foldSGR rest style{inverse = False}
    29 : rest -> foldSGR rest style{struck = False}
    39 : rest -> foldSGR rest style{foreground = Nothing}
    49 : rest -> foldSGR rest style{background = Nothing}
    38 : 5 : n : rest -> foldSGR rest style{foreground = Just (Indexed (byte n))}
    38 : 2 : r : g : b : rest -> foldSGR rest style{foreground = Just (RGB (byte r) (byte g) (byte b))}
    48 : 5 : n : rest -> foldSGR rest style{background = Just (Indexed (byte n))}
    48 : 2 : r : g : b : rest -> foldSGR rest style{background = Just (RGB (byte r) (byte g) (byte b))}
    n : rest
        | n >= 30 && n <= 37 -> foldSGR rest style{foreground = Just (Indexed (byte (n - 30)))}
        | n >= 90 && n <= 97 -> foldSGR rest style{foreground = Just (Indexed (byte (n - 82)))}
        | n >= 40 && n <= 47 -> foldSGR rest style{background = Just (Indexed (byte (n - 40)))}
        | n >= 100 && n <= 107 -> foldSGR rest style{background = Just (Indexed (byte (n - 92)))}
        | otherwise -> foldSGR rest style

byte :: Int -> Word8
byte = fromIntegral . max 0 . min 255

-- | The lines of the stream, the one being written last, each as text that sets the colours of every run that is not plain and says no more: a line stands by itself, whatever the lines before it set. Nothing follows the last line, so a stream that ended in a line feed has an empty last line.
render :: Stream -> Text
render = Text.intercalate "\n" . map renderedLine . written

-- | The lines as `render` has them, each as its runs of one style.
spans :: Stream -> [[Span]]
spans = map (map spanOf . NonEmpty.groupBy (\(Glyph _ one) (Glyph _ other) -> one == other) . toList) . written
  where
    spanOf run@(Glyph _ style :| _) = Span style (Text.pack [character | Glyph character _ <- toList run])

written :: Stream -> [Seq Glyph]
written stream = toList (stream.first <> omitted <> stream.last |> stream.line)
  where
    omitted = Seq.fromList [Seq.fromList [Glyph character plainStyle{dim = True} | character <- "… " <> show stream.dropped <> " lines left out …"] | stream.dropped > 0]

renderedLine :: Seq Glyph -> Text
renderedLine glyphs = Text.concat (go plainStyle (toList glyphs))
  where
    go _ [] = []
    go current (Glyph character style : rest) = [sequence' | style /= current, let { sequence' = sgr style }] <> [Text.singleton character] <> go style rest
    sgr :: Style -> Text
    sgr style =
        "\ESC["
            <> Text.intercalate ";" (map (Text.pack . show) (0 : [1 | style.bold] <> [2 | style.dim] <> [3 | style.italic] <> [4 | style.underline] <> [7 | style.inverse] <> [9 | style.struck] <> colour 30 style.foreground <> colour 40 style.background))
            <> "m"
    colour :: Int -> Maybe Color -> [Int]
    colour base = \case
        Nothing -> []
        Just (Indexed n) | n < 8 -> [base + fromIntegral n] | n < 16 -> [base + 60 + fromIntegral n - 8]
        Just (Indexed n) -> [base + 8, 5, fromIntegral n]
        Just (RGB r g b) -> [base + 8, 2, fromIntegral r, fromIntegral g, fromIntegral b]

-- | The characters of one line of text as `render` writes it, and the style of each by its place in them: what is left of the line once its escape sequences have been taken out.
lineOf :: Text -> (Text, Int -> Style)
lineOf source = starts `seq` text `seq` (text, \column -> if column < Text.length text then maybe plainStyle snd (IntMap.lookupLE column starts) else plainStyle)
  where
    glyphs = toList (write source empty).line
    text = Text.pack [character | Glyph character _ <- glyphs]
    -- where each run of a style starts, as the glyphs take fifty times the memory of the text
    starts = IntMap.fromDistinctAscList [(column, style) | (column, before, Glyph _ style) <- zip3 [0 ..] (Nothing : map (\(Glyph _ earlier) -> Just earlier) glyphs) glyphs, before /= Just style]
