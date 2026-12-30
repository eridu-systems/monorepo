-- | The keys of normal mode: the motions, the commands on the selection, and the keys that start inserting. A key is added only if vim or Helix has it.
module Hekhal.Internal.Vim (
    Pending,
    noPending,
    showPending,
    Command (..),
    Insertion (..),
    Step (..),
    feed,
) where

import Data.Char (digitToInt, isDigit)
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)

import Data.Text qualified as Text
import Dub.Key (Key (..), Modifier (..))

import Hekhal.Internal.Motion (Find (..), Motion (..))

-- | A command as typed so far: its count, and the key waiting for another to complete it.
data Pending = Pending {counted :: Maybe Int, prefix :: Maybe Prefix}

data Prefix = AfterG | Seeking Find Bool

-- | No command is under way.
noPending :: Pending
noPending = Pending Nothing Nothing

-- | The keys typed, as showcmd shows them.
showPending :: Pending -> Text
showPending Pending{counted, prefix} = foldMap (Text.pack . show) counted <> foldMap prefixKey prefix
  where
    prefixKey AfterG = "g"
    prefixKey (Seeking f _) = Text.singleton (findKey f)

-- | A command that keys make.
data Command
    = -- | A motion, its count, and whether Alt asks for it from the opposite side of the selection.
      Move Motion (Maybe Int) Bool
    | -- | Extends the selection: motions add to it, until it is toggled again.
      ToggleSelect
    | -- | Vim's `s` and `S`.
      Substitute
    | SubstituteLines
    | FirstWidget
    | -- | To what this answers.
      ToAnswered
    | LastWidget
    | StartInsert Insertion
    | -- | One character at the right edge, or the left one if Alt asks.
      Collapse Bool
    | -- | Joins the line of the selection with the next.
      JoinLines
    | -- | The last f, t, F or T again, or the other way round, as many times.
      RepeatFind Bool (Maybe Int) Bool
    | -- | The last command again.
      RepeatCommand
    | Cut
    | Copy
    | CutLines
    | CopyLines
    | PasteAfter
    | PasteBefore
    | Undo
    | Redo
    | -- | Any other key, which more than a text widget takes.
      OtherKey Key [Modifier]

collapseKey :: Char
collapseKey = ','

-- | Where i, a, Alt-i, Alt-a, I, A, o and O start inserting: Alt-i before the selection's last character, Alt-a after its first.
data Insertion = AtCursor | AfterCursor | BeforeLastCharacter | AfterFirstCharacter | AtIndentEnd | AtLineEnd | BelowLine | AboveLine
    deriving (Eq)

-- | What the next key does: continue a command, run one, or cancel.
data Step = Typing Pending | Run Command | Cancelled

-- | What normal mode makes of a key after those typed. Alt swaps the end of the selection a motion moves, whatever the motion is, and so is the same for all of them: it asks for the key without it, and if that is a motion, a collapse or a repeat of one, has it from the other end.
feed :: Pending -> Key -> [Modifier] -> Step
feed pending key modifiers
    | MAlt `elem` modifiers
    , Nothing <- pending.prefix = case feedUnmodified pending key (filter (/= MAlt) modifiers) of
        Run (Move motion count _) -> Run (Move motion count True)
        Run (RepeatFind backwards count _) -> Run (RepeatFind backwards count True)
        Run (Collapse _) -> Run (Collapse True)
        Run (StartInsert AtCursor) -> Run (StartInsert BeforeLastCharacter)
        Run (StartInsert AfterCursor) -> Run (StartInsert AfterFirstCharacter)
        Typing p | Just (Seeking sought _) <- p.prefix -> Typing p{prefix = Just (Seeking sought True)}
        _ -> Run (OtherKey key modifiers)
    | otherwise = feedUnmodified pending key modifiers

feedUnmodified :: Pending -> Key -> [Modifier] -> Step
feedUnmodified pending key modifiers = case (pending.prefix, key, modifiers) of
    (Just (Seeking f opposite), KChar c, []) -> Run (Move (Seek f c) pending.counted opposite)
    (Just AfterG, KChar 'g', []) -> Run FirstWidget
    (Just AfterG, KChar 'd', []) -> Run ToAnswered
    (Just _, _, _) -> Cancelled
    (_, KChar c, [])
        | isDigit c, c /= '0' || isJust pending.counted -> Typing pending{counted = Just (min 99_999_999 (maybe 0 (* 10) pending.counted + digitToInt c))}
    (_, KChar 'g', []) -> Typing pending{prefix = Just AfterG}
    (_, KChar 'G', []) -> Run LastWidget
    (_, KChar 'd', []) -> Run ToggleSelect
    (_, KChar 's', []) -> Run Substitute
    (_, KChar 'S', []) -> Run SubstituteLines
    (_, KChar c, []) | Just f <- findFor c -> Typing pending{prefix = Just (Seeking f False)}
    (_, KChar 'x', []) -> Run Cut
    (_, KChar 'c', []) -> Run Copy
    (_, KChar 'X', []) -> Run CutLines
    (_, KChar 'C', []) -> Run CopyLines
    (_, KChar 'v', []) -> Run PasteAfter
    (_, KChar 'V', []) -> Run PasteBefore
    (_, KChar 'z', []) -> Run Undo
    (_, KChar 'Z', []) -> Run Redo
    (_, KChar c, []) | Just m <- motionFor c -> Run (Move m pending.counted False)
    (_, KChar c, []) | c == collapseKey -> Run (Collapse False)
    (_, KChar ';', []) -> Run (RepeatFind False pending.counted False)
    (_, KChar ':', []) -> Run (RepeatFind True pending.counted False)
    (_, KChar '.', []) -> Run RepeatCommand
    (_, KChar 'J', []) -> Run JoinLines
    (_, KChar '%', []) -> Run (Move MatchingBracket pending.counted False)
    (_, KChar c, []) | Just i <- insertionFor c -> Run (StartInsert i)
    _ -> Run (OtherKey key modifiers)

insertionFor :: Char -> Maybe Insertion
insertionFor = \case
    'i' -> Just AtCursor
    'a' -> Just AfterCursor
    'I' -> Just AtIndentEnd
    'A' -> Just AtLineEnd
    'o' -> Just BelowLine
    'O' -> Just AboveLine
    _ -> Nothing

findKey :: Find -> Char
findKey = \case
    Find True False -> 'f'
    Find True True -> 't'
    Find False False -> 'F'
    Find False True -> 'T'

findFor :: Char -> Maybe Find
findFor c = find ((== c) . findKey) [Find forwards stopping | forwards <- [True, False], stopping <- [False, True]]

motionFor :: Char -> Maybe Motion
motionFor = \case
    'h' -> Just LeftChar
    'l' -> Just RightChar
    'j' -> Just DownLine
    'k' -> Just UpLine
    'w' -> Just NextWordStart
    'W' -> Just PrevWordStart
    'e' -> Just NextWordEnd
    'E' -> Just PrevWordEnd
    '0' -> Just LineStart
    '^' -> Just FirstNonBlank
    '$' -> Just LineEnd
    _ -> Nothing
