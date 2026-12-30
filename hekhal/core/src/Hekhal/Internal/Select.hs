-- | The selection: one run of the text, from `start` up to, not including, `end`, over the text as one string with a line break ending every line but the last. There is no cursor. A selection has a left edge, its first character, and a right edge, its last, and a motion moves one of them, never past the end of a line. A selection of nothing is an empty line, or a place to insert at, and is drawn as one cell.
module Hekhal.Internal.Select (
    Selection (..),
    selectionText,
    EndMove (..),
    endGap,
    extendedTo,
    enteringStop,
    wordStops,
    endMove,
    collapsedTo,
    characterAt,
    lineBounds,
) where

import Control.Monad (guard)
import Data.Char (isAlphaNum, isAscii, isPunctuation, isSpace, isSymbol)
import Data.List (groupBy)
import Data.Maybe (listToMaybe)
import Data.Text (Text)

import Data.Text qualified as Text

import Hekhal.Internal.Motion (Edge (..), Find (..), Motion (..))

-- | A span of a text, from where it starts to where it ends.
data Selection = Selection {start :: Int, end :: Int}
    deriving (Eq, Show)

-- | The part of the text that the selection spans.
selectionText :: Text -> Selection -> Text
selectionText text selection = Text.take (selection.end - selection.start) (Text.drop selection.start text)

data Category = Blank | WordCharacter | Punctuation | Other
    deriving (Eq)

category :: Char -> Category
category c
    | isSpace c = Blank
    | isAlphaNum c || c == '_' = WordCharacter
    | isPunctuation c || (isAscii c && isSymbol c) = Punctuation
    | otherwise = Other

-- | Where the line the index is in starts, and where it ends: at its line break, or the text's end.
lineBounds :: Text -> Int -> (Int, Int)
lineBounds text i = (Text.length (Text.dropWhileEnd (/= '\n') before), Text.length before + Text.length (Text.takeWhile (/= '\n') after))
  where
    (before, after) = Text.splitAt i text

wordsOfText :: Text -> [(Int, Int)]
wordsOfText = go 0 . Text.splitOn "\n"
  where
    go _ [] = []
    go offset (line : rest) = [(offset + ws, offset + we) | (ws, we) <- wordsOfLine line] <> go (offset + Text.length line + 1) rest
    wordsOfLine line = [(fst first, fst final + 1) | run@(first : _) <- runs, let final = last run, category (snd first) /= Blank]
      where
        runs = groupBy (\a b -> category (snd a) == category (snd b)) (zip [0 ..] (Text.unpack line))

-- | The character at an index, or nothing, at a line's end.
characterAt :: Text -> Int -> Selection
characterAt text i
    | i >= size || Text.index text i == '\n' = Selection (min i size) (min i size)
    | otherwise = Selection i (i + 1)
  where
    size = Text.length text

-- | The index of the character an edge is: the first of the selection, or the last.
edgeCell :: Edge -> Selection -> Int
edgeCell LeftEdge selection = selection.start
edgeCell RightEdge selection = max selection.start (selection.end - 1)

-- | A selection of the one character at an edge.
collapsedTo :: Edge -> Selection -> Selection
collapsedTo edge selection
    | selection.start >= selection.end = selection
    | otherwise = Selection (edgeCell edge selection) (edgeCell edge selection + 1)

-- | A motion's move of an end of the selection, which is a gap between characters: the gap it came to, and the object it went by, which normal mode selects: the character before the gap if the end is the right one, or after it if the left, or for words the word that ends, or starts, there.
data EndMove = EndMove {landing :: Int, object :: Selection}

-- | The gap an end of the selection is at.
endGap :: Edge -> Selection -> Int
endGap LeftEdge selection = selection.start
endGap RightEdge selection = selection.end

-- | The selection with its end moved to a gap, whichever of the two is then first.
extendedTo :: Edge -> Int -> Selection -> Selection
extendedTo edge gap selection = ordered gap (endGap (otherEdge edge) selection)

otherEdge :: Edge -> Edge
otherEdge LeftEdge = RightEdge
otherEdge RightEdge = LeftEdge

ordered :: Int -> Int -> Selection
ordered a b = Selection (min a b) (max a b)

-- | Where a word motion that comes into a text from the one before it, or after it, first stops: at the first word's start or end going forward, at the last one's going back; nothing if the text has no word.
enteringStop :: Motion -> Text -> Maybe Int
enteringStop motion = listToMaybe . wordStops motion

-- | Where a motion by words stops in a text, in the order that it comes to them.
wordStops :: Motion -> Text -> [Int]
wordStops motion text = case motion of
    NextWordStart -> map fst words'
    NextWordEnd -> map snd words'
    PrevWordStart -> map fst (reverse words')
    PrevWordEnd -> map snd (reverse words')
    _ -> []
  where
    words' = wordsOfText text

-- | A motion's move of an end of the selection, of that many repeats; nothing if there is nowhere to go. A motion has stops, the gaps it goes between, and moves its end to the next one that way: the right end going forward, the left going back (the other if Alt asks). Normal mode selects what that end passed over, the selection having collapsed to the end it moves. The stops of `w` are the starts of words and the end of the text, those of `e` the ends of words, of `f c` the gaps after each `c` in the line, of `t c` those before them, and of `h` and `l` every gap in the line; words go across lines.
endMove :: Edge -> Motion -> Int -> Text -> Selection -> Maybe EndMove
endMove edge motion count text selection = case motion of
    FirstNonBlank -> lineTo firstNonBlank
    LineStart -> lineTo startLine
    LineEnd -> lineTo endLine
    MatchingBracket -> bracketStop >>= \g -> reaching g (ordered gap)
    _ -> stopMove
  where
    gap = endGap edge selection
    (startLine, endLine) = lineBounds text gap
    bracketStop = case edge of
        RightEdge -> bracketStopOf (gap - 1)
        LeftEdge -> bracketStopOf gap
    bracketStopOf i = case matchOf i of
        Just m | isOpener i -> Just (m + 1)
        Just m -> Just m
        Nothing -> listToMaybe [m + 1 | k <- [gap - 1, gap - 2 .. 0], isOpener k, Just m <- [matchOf k], m >= gap]
    isOpener i = i >= 0 && i < Text.length text && Text.index text i `elem` ("([{" :: String)
    matchOf i = do
        guard (i >= 0 && i < Text.length text)
        let c = Text.index text i
        (partner, forwards) <- lookup c bracketPairs
        scanFor c partner forwards (1 :: Int) (if forwards then i + 1 else i - 1)
    scanFor c partner forwards depth k
        | k < 0 || k >= Text.length text = Nothing
        | d == c = scanFor c partner forwards (depth + 1) next
        | d == partner = if depth == 1 then Just k else scanFor c partner forwards (depth - 1) next
        | otherwise = scanFor c partner forwards depth next
      where
        d = Text.index text k
        next = if forwards then k + 1 else k - 1
    bracketPairs = concat [[(o, (c, True)), (c, (o, False))] | (o, c) <- zip "([{" ")]}"]
    nth :: [a] -> Maybe a
    nth objects = listToMaybe (drop (max 1 count - 1) objects)
    firstNonBlank = startLine + Text.length (Text.takeWhile (\c -> c /= '\n' && isSpace c) (Text.drop startLine text))
    reaching g make = if g == gap || g < startLine || g > endLine then Nothing else Just (EndMove g (make g))
    lineTo g = reaching g (ordered gap)
    stopMove = do
        stops <- stopsOf
        let ahead
                | movesForward = [g | g <- stops, g > gap]
                | otherwise = reverse [g | g <- stops, g < gap]
        stop <- nth ahead
        Just (EndMove stop (ordered gap stop))
    movesForward = case motion of
        RightChar -> True
        NextWordStart -> True
        NextWordEnd -> True
        Seek find _ -> find.forward
        _ -> False
    stopsOf = case motion of
        LeftChar -> Just [startLine .. endLine]
        RightChar -> Just [startLine .. endLine]
        NextWordStart -> Just (starts <> [Text.length text])
        PrevWordStart -> Just (0 : starts)
        NextWordEnd -> Just ends
        PrevWordEnd -> Just ends
        Seek find wanted -> Just [if find.forward /= find.till then i + 1 else i | i <- [startLine .. endLine - 1], Text.index text i == wanted]
        _ -> Nothing
    (starts, ends) = (map fst (wordsOfText text), map snd (wordsOfText text))
