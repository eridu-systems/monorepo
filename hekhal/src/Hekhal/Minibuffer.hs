-- | A text to type a command in, which is a proper text: Escape goes to normal mode, and there is no leaving it but by Ctrl-C or by closing the parenthesis it opens with, which runs what is typed. Tab completes: the candidates it is given are listed in a float, and tab goes through them and Enter accepts the chosen one.
module Hekhal.Minibuffer (
    Minibuffer,
    Candidate (..),
    Offered (..),
    Outcome (..),
    open,
    enter,
    suggestion,
    withSuggestion,
    press,
    offer,
    typed,
    registerText,
    rowsTaken,
    modeName,
    inputWindow,
    inputFrame,
    completionFloat,
    listed,
    selectedCandidate,
    wheel,
    isCycling,
) where

import Data.Char (isSpace)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Sequence qualified as Seq
import Data.Text (Text)

import Data.Text qualified as Text
import Dub.Key (Key (..), Modifier (..))

import Hekhal.Cell (textWidth)
import Hekhal.Floating (FloatingWindow (..))
import Hekhal.Terminal.Widget
import Hekhal.Text (Cursored (..), Flow (..), Mode (..), Register (..), Selection (..), TextState (..), TextWidget (..), contents, layoutWidth, rowsOfLine, textWidget)
import Hekhal.View (Rectangle (..), Span (..), Style (..), plainStyle)
import Hekhal.Window hiding (modeName)
import Hekhal.Window qualified
import Replumb.Completion (Ending (..), Scan (..), scan, tidy)
import Replumb.Entry (Kind)

-- | A way to finish what is typed: what it replaces the end with, how to list it, what to say of it when it is the one chosen, and what a path is, if it completes one, which colours its label as a listing's are.
data Candidate = Candidate {replacement :: Text, label :: Text, info :: IO (Maybe Text), kind :: Maybe Kind}

-- | What the end of the input can be replaced with: that many characters of it, by any of the candidates.
data Offered = Offered {replacing :: Int, candidates :: [Candidate]}

-- | A line to type in at the bottom of the screen, with its history and completions.
data Minibuffer = Minibuffer
    { input :: Window
    , cycling :: Maybe Cycling
    , history :: [Text]
    -- ^ What was run before, newest first.
    , searching :: Maybe Search
    }

data Search = Search {draft :: Text, newer :: [Text], older :: [Text]}

data Cycling = Cycling {base :: Text, offered :: Offered, chosen :: Int, firstShown :: Int}

-- | What a key does to the minibuffer.
data Outcome
    = Editing Minibuffer
    | Cancelled
    | Submitted Text
    | -- | Tab: the text before the cursor, which wants candidates, which 'offer' takes.
      WantsCompletions Text Minibuffer

-- | A minibuffer that has just got its opening parenthesis, given what was run before, newest first.
open :: [Text] -> Minibuffer
open = startingWith "("

-- | A minibuffer that has no opening parenthesis yet, as when the cursor moves into it from below: typing `(` gives it one, and other keys that insert text leave it.
enter :: [Text] -> Minibuffer
enter = startingWith ""

startingWith :: Text -> [Text] -> Minibuffer
startingWith text history = Minibuffer (insertingAt inputPath text) Nothing history Nothing

inputTree :: Widget
inputTree = stack False [Leaf (textWidget Haskell True ""){gutter = 0}]

inputPath :: Path
inputPath = [Coordinates (Number 0) 0]

inputText :: Window -> Maybe Cursored
inputText = textAt inputTree inputPath

-- | The rest of the newest entry of the history that goes on from what is typed, which is shown dim after it and which the right arrow takes (and `l` in normal mode, when it has nowhere to go), while the cursor is at the end of what is typed: not for whitespace alone, nor while going through candidates or matches.
suggestion :: Minibuffer -> Maybe Text
suggestion minibuffer = case (minibuffer.cycling, minibuffer.searching, inputText minibuffer.input) of
    (Nothing, Nothing, Just text)
        | text.state.selection.end == Text.length (contents text.widget), Text.any (not . isSpace) (Text.drop 1 (contents text.widget)) -> listToMaybe [more | entry <- minibuffer.history, Just more <- [Text.stripPrefix (contents text.widget) entry], not (Text.null more)]
    _ -> Nothing

-- | What its text's last copy or cut put in the register, as in any text.
registerText :: Minibuffer -> Text
registerText minibuffer = minibuffer.input.register.text

-- | What is typed.
typed :: Minibuffer -> Text
typed minibuffer = maybe "" (contents . (.widget)) (inputText minibuffer.input)

-- | The window that holds the typed text.
inputWindow :: Minibuffer -> Window
inputWindow minibuffer = minibuffer.input

-- | What the typed text looks like in a rectangle of the size, dimmed while a list of candidates has the keys.
inputFrame :: Int -> Int -> Minibuffer -> Frame
inputFrame width height minibuffer = frame inputTree width height (unfocused (not (isCycling minibuffer)) minibuffer.input)

closed :: Text -> Bool
closed text =
    "(" `Text.isPrefixOf` text && ")" `Text.isSuffixOf` text && case scan (Text.unpack text) of
        Open InCode _ [] -> True
        _ -> False

-- | How many rows of the screen the minibuffer takes, drawn that wide: its lines, wrapped, but for at most a few.
rowsTaken :: Int -> Minibuffer -> Int
rowsTaken width minibuffer = case inputText minibuffer.input of
    Just text -> min maxHeight (sum [length (rowsOfLine (layoutWidth width text.widget) text.widget r) | r <- [0 .. Seq.length text.widget.lines - 1]])
    _ -> 1

maxHeight :: Int
maxHeight = 6

-- | The mode of the minibuffer's own text, as the status line shows it.
modeName :: Minibuffer -> Text
modeName minibuffer = Hekhal.Window.modeName minibuffer.input

withText :: Text -> Minibuffer -> Minibuffer
withText text minibuffer = minibuffer{input = insertingAt inputPath text}

matchesOf :: Text -> [Text] -> [Text]
matchesOf draft history = nubOrdText [entry | entry <- history, Text.drop 1 draft `Text.isInfixOf` entry, entry /= draft]
  where
    nubOrdText = foldr (\e rest -> e : filter (/= e) rest) []

-- | The outcome of the key, with its modifiers, pressed in a minibuffer of the width on a screen of the height. Down, or `j` in normal mode, with nowhere further to go in the text and no history entry to go back from, leaves it as Control and c does.
press :: Int -> Int -> Key -> [Modifier] -> Minibuffer -> Outcome
press width screenHeight key modifiers minibuffer = case (key, modifiers) of
    (KChar 'c', [MCtrl]) -> Cancelled
    (KRight, []) | inInsertMode, Just more <- suggestion minibuffer -> Editing (withText (typed minibuffer <> acceptable (typed minibuffer) more) minibuffer){cycling = Nothing}
    (KChar 'l', []) | not inInsertMode, stuck (KChar 'l'), Just more <- suggestion minibuffer -> Editing (withText (typed minibuffer <> acceptable (typed minibuffer) more) minibuffer){cycling = Nothing}
    (KUp, []) | inInsertMode || isJust minibuffer.searching -> Editing (older' minibuffer)
    (KChar 'k', []) | not inInsertMode, stuck (KChar 'k') -> Editing (older' minibuffer)
    (KDown, []) | Just search <- minibuffer.searching -> Editing (newer' search minibuffer)
    (KChar 'j', []) | not inInsertMode, Just search <- minibuffer.searching, stuck (KChar 'j') -> Editing (newer' search minibuffer)
    (KDown, []) | stuck KDown -> Cancelled
    (KChar 'j', []) | not inInsertMode, stuck (KChar 'j') -> Cancelled
    (KTab, []) | inInsertMode -> tab 1
    (KChar 'i', [MCtrl]) | inInsertMode -> tab 1
    (KBackTab, []) | inInsertMode -> tab (-1)
    (KChar 'p', [MCtrl]) | Just _ <- minibuffer.cycling -> tab (-1)
    (KChar 'n', [MCtrl]) | Just _ <- minibuffer.cycling -> tab 1
    (KEnter, []) | Just _ <- minibuffer.cycling -> Editing minibuffer{cycling = Nothing}
    (KEnter, []) | inInsertMode -> typing KEnter [MAlt]
    (KChar 'u', [MCtrl]) | inInsertMode, not (Text.null (typed minibuffer)) -> Editing minibuffer{input = parenthesised (handled key modifiers), cycling = Nothing, searching = Nothing}
    (KChar ')', []) | inInsertMode, closed (typedAfter (KChar ')') []) -> Submitted (Text.pack (tidy (Text.unpack (typedAfter (KChar ')') []))))
    _ -> typing key modifiers
  where
    inInsertMode = minibuffer.input.mode == Insert
    stuck k = selectionOf (handled k []) == selectionOf minibuffer.input
    selectionOf w = (.state.selection) <$> inputText w
    handled k m = afterParenthesis (pressing k m minibuffer.input)
    pressing k m w = reveal inputTree width maxHeight (fst (handleKey inputTree width maxHeight k m w))
    -- what is typed goes after the opening parenthesis
    afterParenthesis w = case inputText w of
        Just text | w.mode == Insert, text.state.selection.end == 0, "(" `Text.isPrefixOf` contents text.widget -> pressing KRight [] w
        _ -> w
    parenthesised w = if maybe False (("(" `Text.isPrefixOf`) . contents . (.widget)) (inputText w) then w else pressing (KChar '(') [] w
    typing k m
        | "(" `Text.isPrefixOf` typedAfter k m || Text.null (typedAfter k m) && Text.null (typed minibuffer) = Editing minibuffer{input = handled k m, cycling = Nothing, searching = Nothing}
        | otherwise = Cancelled
    typedAfter k m = typed (minibuffer{input = handled k m})
    tab step = case minibuffer.cycling of
        Nothing -> WantsCompletions (typed minibuffer) minibuffer
        Just cycling -> Editing (revealed width screenHeight (cycled step cycling minibuffer))

acceptable :: Text -> Text -> Text
acceptable before more = if closed (before <> more) then Text.dropEnd 1 more else more

unclosed :: Text -> Text
unclosed entry = if closed entry then Text.dropEnd 1 entry else entry

older' :: Minibuffer -> Minibuffer
older' minibuffer = case minibuffer.searching of
    Nothing -> case matchesOf (typed minibuffer) minibuffer.history of
        [] -> minibuffer
        match : rest -> (withText (unclosed match) minibuffer){searching = Just (Search (typed minibuffer) [] rest), cycling = Nothing}
    Just search -> case search.older of
        [] -> minibuffer
        match : rest -> (withText (unclosed match) minibuffer){searching = Just search{newer = typed minibuffer : search.newer, older = rest}}

newer' :: Search -> Minibuffer -> Minibuffer
newer' search minibuffer = case search.newer of
    [] -> (withText search.draft minibuffer){searching = Nothing}
    match : rest -> (withText (unclosed match) minibuffer){searching = Just search{newer = rest, older = typed minibuffer : search.older}}

-- | The minibuffer, given the candidates for the text before the cursor: none leaves it be, one is taken, and more are listed and the first is put in.
offer :: Offered -> Minibuffer -> Minibuffer
offer offered minibuffer = case offered.candidates of
    [] -> minibuffer
    [only] -> withText (replaced base only) minibuffer
    _ -> cycled 1 Cycling{base, offered, chosen = -1, firstShown = 0} minibuffer
  where
    base = typed minibuffer
    replaced text candidate = Text.dropEnd offered.replacing text <> candidate.replacement

cycled :: Int -> Cycling -> Minibuffer -> Minibuffer
cycled step cycling minibuffer = case cycling.offered.candidates of
    [] -> minibuffer
    candidates ->
        chosenAt ((cycling.chosen + step) `mod` length candidates) cycling minibuffer

chosenAt :: Int -> Cycling -> Minibuffer -> Minibuffer
chosenAt chosen cycling minibuffer = (withText (Text.dropEnd cycling.offered.replacing cycling.base <> candidate.replacement) minibuffer){cycling = Just cycling{chosen}}
  where
    candidate = cycling.offered.candidates !! chosen

-- | The float of candidates scrolled by that many rows, on a screen of the height, with the minibuffer of the width: the chosen candidate stays chosen unless it would leave the rows shown, and then the nearest shown one is.
wheel :: Int -> Int -> Int -> Minibuffer -> Minibuffer
wheel miniWidth screenHeight rows minibuffer = case minibuffer.cycling of
    Just cycling
        | not (null cycling.offered.candidates) ->
            let shown = max 1 (floatHeight miniWidth screenHeight minibuffer cycling - 2)
                top = max 0 (min (length cycling.offered.candidates - shown) (cycling.firstShown + rows))
                chosen = max top (min (top + shown - 1) cycling.chosen)
                scrolledTo = cycling{firstShown = top}
             in if chosen == cycling.chosen || cycling.chosen < 0 then minibuffer{cycling = Just scrolledTo} else chosenAt chosen scrolledTo minibuffer
    _ -> minibuffer

-- | Whether tab is going through a list of candidates, which then has the keys' focus.
isCycling :: Minibuffer -> Bool
isCycling = isJust . (.cycling)

-- | The candidate that tab has put in the input, if it is going through candidates.
selectedCandidate :: Minibuffer -> Maybe Candidate
selectedCandidate minibuffer = case minibuffer.cycling of
    Just cycling | cycling.chosen >= 0 -> listToMaybe (drop cycling.chosen cycling.offered.candidates)
    _ -> Nothing

floatHeight :: Int -> Int -> Minibuffer -> Cycling -> Int
floatHeight miniWidth screenHeight minibuffer cycling = min (screenHeight - rowsTaken miniWidth minibuffer) (length cycling.offered.candidates + 2)

revealed :: Int -> Int -> Minibuffer -> Minibuffer
revealed miniWidth screenHeight minibuffer = case minibuffer.cycling of
    Just cycling ->
        let shown = max 1 (floatHeight miniWidth screenHeight minibuffer cycling - 2)
            top = max 0 (min (length cycling.offered.candidates - shown) (if cycling.chosen < cycling.firstShown then cycling.chosen else if cycling.chosen >= cycling.firstShown + shown then cycling.chosen - shown + 1 else cycling.firstShown))
         in minibuffer{cycling = Just cycling{firstShown = top}}
    Nothing -> minibuffer

-- | What the candidates are listed as while they are gone through, and the number of the chosen one.
listed :: Minibuffer -> Maybe ([Text], Int)
listed minibuffer = case minibuffer.cycling of
    Just cycling | not (null cycling.offered.candidates) -> Just (map (.label) cycling.offered.candidates, cycling.chosen)
    _ -> Nothing

-- | The candidates in a float, with the chosen one selected, flush left under the minibuffer, which is as wide as the first width, on a screen as wide and as tall as the others.
completionFloat :: Int -> Int -> Int -> Minibuffer -> Maybe FloatingWindow
completionFloat miniWidth screenWidth screenHeight minibuffer = case minibuffer.cycling of
    Just cycling
        | not (null cycling.offered.candidates) ->
            let labels = map (.label) cycling.offered.candidates
                top = rowsTaken miniWidth minibuffer
                width = min screenWidth (maximum (5 : map ((+ 4) . textWidth) labels))
                listHeight = floatHeight miniWidth screenHeight minibuffer cycling
                rows = [Leaf (textWidget (maybe Wrapped (Listed . pure) candidate.kind) False candidate.label){gutter = 0} | candidate <- cycling.offered.candidates]
             in Just
                    FloatingWindow
                        { title = ""
                        , rectangle = Rectangle 0 top width listHeight
                        , tree = stack True rows
                        , cursor = (window (OnWidget [Coordinates (Number cycling.chosen) 0])){scrollOffsets = Map.fromList [([], Scroll (Number cycling.firstShown) 0 False) | cycling.firstShown > 0]}
                        }
    _ -> Nothing

-- | The rows of the minibuffer as drawn, with what is suggested dim after the cursor, in as many columns as are left in its row.
withSuggestion :: Int -> Minibuffer -> Frame -> [[Span]]
withSuggestion width minibuffer shown = case (suggestion minibuffer, shown.cursor) of
    (Just more, Just (x, y)) | x < width -> [if i == y then upTo x row <> [Span plainStyle{dim = True} (Text.pack (take (width - x) (Text.unpack more)))] else row | (i, row) <- zip [0 ..] shown.rows]
    _ -> shown.rows
  where
    upTo columns = go columns
      where
        go n spans = case spans of
            _ | n <= 0 -> []
            [] -> []
            Span style text : rest ->
                let taken = Text.pack (take n (Text.unpack text))
                 in Span style taken : go (n - textWidth taken) rest
