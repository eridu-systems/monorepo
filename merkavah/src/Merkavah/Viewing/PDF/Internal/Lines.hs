{-# LANGUAGE StrictData #-}

-- | A page's boxes as lines, in the order in which they were written, which is the reading order also where there are two columns.
module Merkavah.Viewing.PDF.Internal.Lines (Line (..), linesOf, areaOf, baselineOf, wordsOf) where

import Data.Char (isAlpha)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Box
import Merkavah.Viewing.PDF.Internal.Formula
import Merkavah.Viewing.PDF.Internal.Symbols (textStyles)
import Merkavah.Viewing.PDF.Internal.Text (plainOf)
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), hull)

-- | The @plain@ text is as a reader sees it. In prose there is no mathematics.
data Line = Line {boxes :: NonEmpty Box, frame :: Frame, atoms :: [Atom], area :: Area, plain :: ~Text, isProse :: Bool}

-- | The rules are lines of their own.
linesOf :: Bool -> [Box] -> [Line]
linesOf isProse = map (lineOf isProse) . (if isProse then reunited else id) . runs

lineOf :: Bool -> NonEmpty Box -> Line
lineOf isProse some = Line{boxes = some, frame, atoms = found, area = around some, plain = plainOf found, isProse}
  where
    frame = frameOf some
    found = [a | (NonEmpty.head some).kind /= Bar, a <- atoms frame (bulleted (map settled (concatMap emphasised (List.groupBy isNextBold (NonEmpty.toList some)))))]
    -- a script is off the baseline by a tenth of an em at least. What is on it is no script in prose, however small.
    settled b = if isProse && abs (b.base - frame.base) < 0.08 * frame.size then sized frame.size b else b
    -- mathptmx has its bold letters from the font for bold italic text. Three in a row are a word.
    emphasised letters = case letters of
        first : _ : _ : _ | Just style <- boldText first -> map (\b -> asWord style (Text.dropEnd 1 (Text.drop 12 b.latex)) b) letters
        _ -> letters
    isNextBold a b = a.size == b.size && abs (a.base - b.base) < 0.02 * a.size && isJust (boldText a) && isJust (boldText b)
    boldText b = case b.kind of
        Sign origin | "\\boldsymbol{" `Text.isPrefixOf` b.latex, Text.length b.latex == 14 -> Map.lookup origin.font textStyles
        _ -> Nothing
    -- a list may have its bullets smaller, or higher or lower than the text
    bulleted = \case
        b : next : more | b.latex `elem` ["\\bullet", "\x2022"], next.area.left - b.area.right > 0.2 * frame.size -> placedAt frame.base (sized frame.size b) : next : more
        others -> others

-- | The parts of one line that a program wrote apart, such as its links after all else.
reunited :: [NonEmpty Box] -> [NonEmpty Box]
reunited some = map snd (List.sortOn fst (concatMap whole (List.groupBy sameBase (List.sortOn (baseOf . snd) (zip [0 :: Int ..] some)))))
  where
    baseOf run = (frameOf run).base
    sameBase (_, a) (_, b) = all ((/= Bar) . (.kind) . NonEmpty.head) [a, b] && abs (baseOf a - baseOf b) < 0.05 * (NonEmpty.head a).size
    whole written = map placed (foldl' together [] (foldr next [] (List.sortOn ((.area.left) . NonEmpty.head . snd) [(n, piece) | (n, run) <- written, piece <- adjacent run])))
      where
        lengths = Map.fromList [(n, length run) | (n, run) <- written]
        originals = Map.fromList written
        -- it has the place of its longest part in the page's order. What nothing was added to stays as it is.
        placed (parts, run) = let n = snd (maximum [(Map.findWithDefault 0 part lengths, negate part) | part <- NonEmpty.toList parts]) in (negate n, if all (== NonEmpty.head parts) parts then Map.findWithDefault run (NonEmpty.head parts) originals else run)
    next (n, run) = \case
        (parts, after) : more | isNext (NonEmpty.last run) (NonEmpty.head after) -> (NonEmpty.cons n parts, run <> after) : more
        others -> (n :| [], run) : others
    -- what was written as one stays so also over a wide gap
    together done (parts, run) = case List.break (any (`elem` parts) . fst) done of
        (before, (parts', run') : after) -> before <> ((parts' <> parts, run' <> run) : after)
        _ -> done <> [(parts, run)]
    adjacent (b :| more) = foldr split [] (zip (b : more) (map Just more <> [Nothing]))
    split (b, following) = \case
        piece : pieces | Just after <- following, isNext b after -> NonEmpty.cons b piece : pieces
        pieces -> (b :| []) : pieces
    isNext a b = let between = b.area.left - a.area.right in between < 0.6 * a.size && between > -0.3 * a.size

-- | The boxes of each line.
runs :: [Box] -> [NonEmpty Box]
runs = \case
    [] -> []
    b : more
        | b.kind == Bar -> (b :| []) : runs more
        | otherwise -> grow (tally b) b.area (b :| []) more
  where
    -- goes along with the frame and the area of the line so far, whose last box is the first here
    grow counts area some (b : rest) | b.kind /= Bar, belongs (frameFrom counts) area b = grow (counts <> tally b) (hull (area :| [b.area])) (NonEmpty.cons b some) rest
    grow _ _ some rest = NonEmpty.reverse some : runs rest
    belongs frame area b
        -- what is over an operator or a relation can come before it
        | b.size > 1.15 * frame.size, hangsOver || marksNote = True
        | onLine frame b || b.kind == Centred && abs (b.base - frame.base) < 0.5 * frame.size = b.area.left > area.right - 2 * frame.size && b.area.left < area.right + 30 * frame.size
        | b.size > 0.85 * frame.size = abs (b.base - frame.base) < 0.3 * frame.size && b.area.left > area.right - 0.5 * frame.size && b.area.left < area.right + 3 * frame.size
        | otherwise = b.base < area.top + 0.5 * frame.size && b.base > area.bottom - 1.1 * frame.size && b.area.right > area.right - 4 * frame.size && b.area.left < area.right + 3 * frame.size
      where
        -- the raised number before a footnote's text or an affiliation
        marksNote = frame.base > b.base + 0.2 * b.size && frame.base < b.base + 0.6 * b.size && b.area.left > area.right - 0.1 * b.size && b.area.left < area.right + b.size
        hangsOver = not (isWord b) && area.right - area.left < 8 * b.size && b.base < frame.base && b.base > frame.base - 2 * b.size && b.area.left < area.right && b.area.right > area.left

isWord :: Box -> Bool
isWord b = case b.kind of Word _ -> b.latex /= "="; _ -> False

areaOf :: NonEmpty Line -> Area
areaOf = hull . NonEmpty.map (.area)

baselineOf :: Line -> Double
baselineOf line = line.frame.base

-- | The words of two letters or more, as a reader sees them.
wordsOf :: Line -> [Text]
wordsOf line = filter ((> 1) . Text.length . Text.filter isAlpha) (Text.words line.plain)
