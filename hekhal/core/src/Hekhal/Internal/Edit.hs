-- | What the keys of normal and insert mode change in a text. An edit is of the text and its selection, which while text is typed is what has been typed.
module Hekhal.Internal.Edit (
    Edit,
    startInsert,
    typeText,
    retype,
    backspace,
    leaveInsert,
    joinLines,
    Register (..),
    linesTouched,
    cut,
    cutLines,
    pasteAfter,
    pasteBefore,
    substitute,
    substituteLines,
) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Internal.Select (Selection (..), characterAt, lineBounds)
import Hekhal.Internal.Vim (Insertion (..))

type Edit = (Text, Selection) -> (Text, Selection)

-- | The text with what is between two places in it replaced.
replaced :: Int -> Int -> Text -> Text -> Text
replaced from to new text = Text.take from text <> new <> Text.drop to text

-- | The index of the selection's last character.
lastOf :: Selection -> Int
lastOf selection = max selection.start (selection.end - 1)

-- | At the place where the insertion starts, with nothing typed.
startInsert :: Insertion -> Edit
startInsert insertion (text, selection) = case insertion of
    AtCursor -> at selection.start
    AfterCursor -> at selection.end
    BeforeLastCharacter -> at (lastOf selection)
    AfterFirstCharacter -> at (min selection.end (selection.start + 1))
    AtIndentEnd -> let (start, end) = lineBounds text selection.start in at (start + Text.length (Text.takeWhile isSpace (Text.take (end - start) (Text.drop start text))))
    AtLineEnd -> at (snd (lineBounds text (lastOf selection)))
    BelowLine -> let end = snd (lineBounds text (lastOf selection)) in (replaced end end "\n" text, Selection (end + 1) (end + 1))
    AboveLine -> let start = fst (lineBounds text selection.start) in (replaced start start "\n" text, Selection start start)
  where
    at place = (text, Selection place place)

-- | Types text at the selection's end, which it then reaches.
typeText :: Text -> Edit
typeText typed (text, Selection start end) = (replaced end end typed text, Selection start (end + Text.length typed))

-- | Replaces so many characters before the selection's end, which is then after what replaces them.
retype :: Int -> Text -> Edit
retype count new (text, Selection start end) = (replaced from end new text, Selection (min start from) (from + Text.length new))
  where
    from = max 0 (end - count)

-- | Deletes the character before the selection's end.
backspace :: Edit
backspace (text, selection@(Selection start end))
    | end == 0 = (text, selection)
    | otherwise = (replaced (end - 1) end "" text, Selection (min start (end - 1)) (end - 1))

-- | Selects the character before where typing was, if it is in the line, and else the one after.
leaveInsert :: Edit
leaveInsert (text, Selection _ end) = (text, if end > fst (lineBounds text end) then Selection (end - 1) end else characterAt text end)

-- | The line of the selection's last character joined with the next, which loses its leading blanks, with one space between, unless nothing is left of it; the space is selected.
joinLines :: Edit
joinLines (text, selection)
    | end >= Text.length text = (text, selection)
    | Text.null (Text.takeWhile (/= '\n') rest) = let joined = Text.take end text <> rest in (joined, characterAt joined end)
    | otherwise = (Text.take end text <> " " <> rest, Selection end (end + 1))
  where
    end = snd (lineBounds text (lastOf selection))
    rest = Text.dropWhile (\character -> character /= '\n' && isSpace character) (Text.drop (end + 1) text)

-- | What cut and copy took: its text, and whether it is whole lines, which paste puts on lines of their own.
data Register = Register {text :: Text, wholeLines :: Bool}
    deriving (Eq, Ord, Show)

-- | The lines the selection touches, from the start of the first to after the line break of the last.
linesTouched :: Text -> Selection -> (Int, Int)
linesTouched text selection = (fst (lineBounds text selection.start), min (Text.length text) (snd (lineBounds text (lastOf selection)) + 1))

-- | Removes the selection, and selects the character that takes its place.
cut :: Edit
cut (text, Selection start end) = let left = replaced start end "" text in (left, characterAt left start)

-- | Removes the lines the selection touches, and selects the character that takes their place.
cutLines :: Edit
cutLines (text, selection) = (left, characterAt left (fst (lineBounds left (min start (Text.length left)))))
  where
    (start, end) = linesTouched text selection
    left
        | end >= Text.length text && start > 0 = Text.take (start - 1) text
        | otherwise = replaced start end "" text

-- | Pastes after the selection, on the line after its last if the register is lines, and selects what was pasted.
pasteAfter :: Register -> Edit
pasteAfter register (text, selection)
    | register.wholeLines = let end = snd (lineBounds text (lastOf selection)); body = Text.dropEnd 1 register.text in (replaced end end ("\n" <> body) text, Selection (end + 1) (end + 1 + Text.length body))
    | otherwise = pasted selection.end register.text text

-- | Pastes before the selection, on the line before its first if the register is lines, and selects what was pasted.
pasteBefore :: Register -> Edit
pasteBefore register (text, selection)
    | register.wholeLines = let start = fst (lineBounds text selection.start); body = Text.dropEnd 1 register.text in (replaced start start (body <> "\n") text, Selection start (start + Text.length body))
    | otherwise = pasted selection.start register.text text

pasted :: Int -> Text -> Text -> (Text, Selection)
pasted place new text = (replaced place place new text, Selection place (place + Text.length new))

-- | Removes the selection, leaving the place it was at to insert in.
substitute :: Edit
substitute (text, Selection start end) = (replaced start end "" text, Selection start start)

-- | Empties the lines the selection touches, but for one line break, leaving the place to insert in.
substituteLines :: Edit
substituteLines (text, selection) = (replaced start kept "" text, Selection start start)
  where
    (start, end) = linesTouched text selection
    kept = if end > start && Text.index text (end - 1) == '\n' then end - 1 else end
