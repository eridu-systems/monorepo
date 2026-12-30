-- | A window: where the cursor is in a tree of widgets, and what it has done to them (what is selected, typed, collapsed, scrolled). The tree is the app's, and is given to each function that needs it; rows are found in it by their identity, so rows that come and go leave the cursor where it was.
module Hekhal.Window (
    Window (..),
    Scroll (..),
    window,
    viewing,
    insertingAt,
    textAt,
    handleKey,
    handleRepeat,
    handleRelease,
    coveredLeaves,
    reveal,
    inSight,
    drawWindow,
    Frame (..),
    frame,
    highlightAt,
    windowScroll,
    showcmd,
    modeName,
    inserting,
    unfocused,
    commandPending,
    scroll,
    scrollingKey,
    cursorPlace,
    copiedBetween,
    unmoved,
) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (elemIndex, inits, isPrefixOf, (!?))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text

import Dub.Key (Key (..), Modifier (..))

import Hekhal.Cell (locate)
import Hekhal.Internal.Arrange
import Hekhal.Internal.Draw
import Hekhal.Internal.Edit (Edit, backspace, cut, cutLines, joinLines, leaveInsert, pasteAfter, pasteBefore, retype, startInsert, substitute, substituteLines, typeText)
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Motion (Edge (..), Find (..), Motion (..), Pos (..), edgeOfMove, flatten, lineLength)
import Hekhal.Internal.Select (characterAt, enteringStop)
import Hekhal.Internal.Vim
import Hekhal.Terminal.Widget
import Hekhal.Text
import Hekhal.View

-- | What the cursor is and has been doing in a tree of widgets.
data Window = Window
    { focus :: Focus
    , pending :: Pending
    , mode :: Mode
    -- ^ The mode, which every text shares.
    , extending :: Bool
    -- ^ Whether motions add to the selection, which `d` toggles, in normal mode.
    , active :: Bool
    -- ^ Whether the cursor is in this window, which the screen shows.
    , selections :: Bool
    -- ^ Whether the selections of its widgets show at all: those of a window the cursor can't reach needn't.
    , register :: Register
    -- ^ What cut and copy last took, which paste puts back.
    , notice :: Text
    -- ^ What the last key has to say, which the status line shows.
    , lastFind :: Maybe (Find, Char, Bool)
    -- ^ The last f, t, F or T, its character, and whether it was asked for from the opposite edge, for `;` and `:`.
    , lastCommand :: Maybe Command
    -- ^ The last command that did something, for `.`.
    , holding :: Hold
    -- ^ Whether the key that started extending the selection is held, which terminals that report releases tell.
    , leading :: Edge
    -- ^ The end of the selection that moved last, which is the one kept in sight.
    , draft :: Maybe (Path, Selection)
    -- ^ The text that scrolling took the cursor out of while it was typed in, and where the cursor was, which the next key goes back to if it is one that starts inserting.
    , straddle :: Maybe Straddle
    -- ^ A selection that goes from one text into others.
    , widgetAnchor :: Maybe Path
    -- ^ Where a selection of widgets began, which goes on to the widget the cursor is on.
    , remembered :: Map Path Coordinates
    -- ^ For each grid, by its path, the widget the cursor was last in, which the cursor goes back to.
    , scrollOffsets :: Map Path Scroll
    -- ^ For each grid that scrolls, by its path, how far.
    , texts :: Map Path TextState
    -- ^ For each text the cursor has visited, by its path, what it did there.
    , indices :: [Int]
    -- ^ The position of each row on the focus path when the cursor was last put in order, which the cursor goes by if its row is gone.
    }

data Straddle = Straddle {anchor :: Path, anchorGap :: Int, forward :: Bool}

data Hold = NotHeld | Holding | HoldUsed
    deriving (Eq)

-- | A window with the cursor where the focus is.
window :: Focus -> Window
window focus =
    Window
        { focus
        , pending = noPending
        , mode = Normal
        , extending = False
        , active = True
        , selections = True
        , register = Register "" False
        , notice = ""
        , lastFind = Nothing
        , lastCommand = Nothing
        , holding = NotHeld
        , leading = RightEdge
        , draft = Nothing
        , straddle = Nothing
        , widgetAnchor = Nothing
        , remembered = rememberedAlong (focusPath focus)
        , scrollOffsets = Map.empty
        , texts = Map.empty
        , indices = []
        }

-- | A window nobody is in, which shows no selection: what floats over the others and only needs scrolling.
viewing :: Window
viewing = (window (OnWidget [Coordinates (Number 0) 0])){active = False, selections = False}

rememberedAlong :: Path -> Map Path Coordinates
rememberedAlong path = Map.fromList [(take n path, step) | (n, step) <- zip [0 ..] path]

-- | A window in insert mode with the cursor at the end of the text at the path, which has the text given instead of its own.
insertingAt :: Path -> Text -> Window
insertingAt path typed = (window (InText path)){mode = Insert, texts = Map.singleton path (TextState (Selection (Text.length typed) (Text.length typed)) Nothing 0 True (Just typed) Nothing)}

-- | The text at the path as the window has it: what was typed in it, and where its selection is.
textAt :: Widget -> Path -> Window -> Maybe Cursored
textAt root path w = case widgetAt path root of
    Just (Leaf leaf) -> Just (editing leaf (Map.lookup path w.texts))
    _ -> Nothing

alterText :: Widget -> Path -> (Cursored -> Cursored) -> Window -> Window
alterText root path f w = case widgetAt path root of
    Just (Leaf leaf) -> w{texts = Map.insert path (stateAfter leaf (f (editing leaf (Map.lookup path w.texts)))) w.texts}
    _ -> w

visit :: Widget -> Path -> Window -> Window
visit root path = alterText root path (\e -> e{state = e.state{visited = True}})

seen :: Window -> Widget -> Widget
seen w root = Map.foldrWithKey (\path state -> reshaped path (overlaid state)) root (Map.filter reshapes w.texts)

reshaped :: Path -> (TextWidget -> TextWidget) -> Widget -> Widget
reshaped [] f = \case
    Leaf text -> Leaf (f text)
    other -> other
reshaped (Coordinates identity c : rest) f = \case
    Branch grid
        | Just i <- rowIndex identity grid ->
            Branch (Grid [if j == i then keyedRow r.key (adjustAt c (reshaped rest f) r.widgets) else r | (j, r) <- zip [0 ..] grid.rows] grid.scrolls grid.spaced)
    other -> other

adjustAt :: Int -> (a -> a) -> [a] -> [a]
adjustAt i f xs = case splitAt i xs of
    (before, x : after) -> before <> (f x : after)
    _ -> xs

leafPaths :: Widget -> [Path]
leafPaths = go []
  where
    go prefix = \case
        Leaf _ -> [prefix]
        Branch grid -> concat [go (prefix <> [Coordinates r.key j]) child | r <- grid.rows, (j, child) <- zip [0 ..] r.widgets]

straddleLeaves :: Widget -> Window -> Straddle -> [Path]
straddleLeaves root w st = case (elemIndex st.anchor paths, elemIndex (focusPath w.focus) paths) of
    (Just a, Just b) -> take (abs (a - b) + 1) (drop (min a b) paths)
    _ -> [focusPath w.focus]
  where
    paths = leafPaths root

straddled :: Widget -> Window -> Window
straddled root w = case (w.straddle, w.focus) of
    (Just st, InText active) -> foldl (\acc path -> alterText root path (setSelection st active path) acc) w (straddleLeaves root w st)
    _ -> w
  where
    setSelection st active path e
        | path == active = e{state = e.state{visited = True}}
        | path == st.anchor = e{state = e.state{selection = if st.forward then Selection st.anchorGap (leafLength e.widget) else Selection 0 st.anchorGap, visited = True}}
        | otherwise = e{state = e.state{selection = Selection 0 (leafLength e.widget), visited = True}}

-- | The texts of the widgets selected as a whole, when the selection is of more than the widget the cursor is on: from the widget a selection of widgets began at to that one, and all they hold.
coveredLeaves :: Widget -> Window -> [Path]
coveredLeaves root w = case (w.focus, w.widgetAnchor) of
    (OnWidget path, Just anchor) ->
        let paths = leafPaths root
            under p = [i | (i, q) <- zip [0 :: Int ..] paths, p `isPrefixOf` q]
            ends = under anchor <> under path
         in if null ends then [] else take (maximum ends - minimum ends + 1) (drop (minimum ends) paths)
    _ -> []

unstraddled :: Widget -> Window -> Window
unstraddled root w = case w.straddle of
    Nothing -> w
    Just st -> foldl (\acc path -> if path == focusPath w.focus then acc else alterText root path resetSelection acc) w{straddle = Nothing} (straddleLeaves root w st)

resetSelection :: Cursored -> Cursored
resetSelection e = e{state = e.state{selection = Selection 0 (min 1 (leafLength e.widget))}}

-- | Whether a command is half typed: a count, `g`, or `f` and the like, which the next key completes.
commandPending :: Window -> Bool
commandPending = not . Text.null . showPending . (.pending)

-- | What is typed of a command, which showcmd shows.
showcmd :: Window -> Text
showcmd w = (if w.extending then "d" else "") <> showPending w.pending

-- | The mode, as the status line shows it.
modeName :: Window -> Text
modeName w = case w.mode of
    Normal -> "N"
    Insert -> "I"

data Direction = West | East | North | South
    deriving (Eq)

-- | The window after a key, which is given the tree and the size the window is drawn at, and the text an editable leaf submitted, if the key did.
handleKey :: Widget -> Int -> Int -> Key -> [Modifier] -> Window -> (Window, Maybe Text)
handleKey root width height key modifiers original = case scrollingKey height key modifiers original of
    Just rows -> (scroll root width height rows original, Nothing)
    Nothing -> ((if unmoved original pressed then inSight else reveal) root width height pressed, submitted)
  where
    (pressed, submitted) = press root width height key modifiers original

press :: Widget -> Int -> Int -> Key -> [Modifier] -> Window -> (Window, Maybe Text)
press root width height key modifiers original = (settled, submitted)
  where
    (moved, submitted) = handleKey' root width height key modifiers original
    tidy m = case m.focus of
        InText path -> visit root path (straddled root m{widgetAnchor = Nothing})
        OnWidget _ -> unstraddled root m
    tidied = tidy moved
    settled = tidied{remembered = Map.union (rememberedAlong (focusPath moved.focus)) tidied.remembered, holding = holdingAfter moved, leading = leadingAfter tidied}
    entered = key == KChar 'd' && null modifiers
    holdingAfter now
        | not now.extending = NotHeld
        | entered && not original.extending = Holding
        | original.holding == Holding && not entered = HoldUsed
        | otherwise = original.holding
    leadingAfter now = case (now.straddle, selectionIn original, selectionIn now) of
        (Just st, _, _) -> if st.forward then RightEdge else LeftEdge
        (_, Just old, Just new)
            | new.end > old.end -> RightEdge
            | new.start /= old.start -> LeftEdge
            | new.end /= old.end -> RightEdge
        _ -> original.leading
      where
        selectionIn w = (.state.selection) <$> textAt root (focusPath now.focus) w

-- | A key that goes on being held: as a press, but not of the key that holds the extending of the selection, which would end it.
handleRepeat :: Widget -> Int -> Int -> Key -> [Modifier] -> Window -> (Window, Maybe Text)
handleRepeat root width height key modifiers w
    | key == KChar 'd' && null modifiers && w.holding /= NotHeld = (w, Nothing)
    | otherwise = handleKey root width height key modifiers w

-- | A key let go: if it held the extending of the selection and something was selected meanwhile, extending ends.
handleRelease :: Key -> [Modifier] -> Window -> Window
handleRelease key modifiers w
    | key == KChar 'd' && null modifiers && w.holding == HoldUsed = w{extending = False, holding = NotHeld, pending = noPending}
    | key == KChar 'd' && null modifiers = w{holding = NotHeld}
    | otherwise = w

handleKey' :: Widget -> Int -> Int -> Key -> [Modifier] -> Window -> (Window, Maybe Text)
handleKey' root width height key modifiers original
    | Just (path, selection) <- original.draft, startsInserting, Just (Leaf _) <- widgetAt path root = ((alterText root path (\e -> e{state = e.state{selection}}) w){focus = InText path, mode = Insert}, Nothing)
    | Just st <- w.straddle, InText path <- w.focus, Just text <- textAt root path w, w.mode /= Insert = straddleKey st path text
    | otherwise = case w.focus of
        OnWidget path -> (onWidget path, Nothing)
        InText path -> case textAt root path w of
            Just text -> inText path text
            _ -> (w, Nothing)
  where
    w = (normalised root original){notice = "", draft = Nothing}
    tree = seen w root
    placedTree = arrange width height tree
    startsInserting = case feed w.pending key modifiers of
        Run (StartInsert _) -> True
        _ -> False
    leafAt p = (.widget) <$> textAt root p w
    normalKey = case key of
        KLeft -> KChar 'h'
        KDown -> KChar 'j'
        KUp -> KChar 'k'
        KRight -> KChar 'l'
        KEnter -> KChar 'j'
        KDel -> KChar 'x'
        k -> k
    onWidget path = case feed w.pending key modifiers of
        Typing pending -> w{pending}
        Run FirstWidget -> goToEnd True path
        Run LastWidget -> goToEnd False path
        Run ToggleSelect -> w{extending = not w.extending, widgetAnchor = if w.extending then w.widgetAnchor else Just path, pending = noPending}
        Run Copy -> copiedWidgets
        Run CopyLines -> copiedWidgets
        Run Cut -> cutWidgets
        Run CutLines -> cutWidgets
        _ -> (onWidgetKey path){pending = noPending}
    widgetsSelected path = if isJust w.widgetAnchor then coveredLeaves root w else [p | p <- leafPaths root, path `isPrefixOf` p]
    copiedWidgets = case w.focus of
        OnWidget path -> w{register = Register (Text.intercalate "\n\n" [contents t | p <- widgetsSelected path, Just t <- [leafAt p]]) False, pending = noPending}
        _ -> w
    cutWidgets = case w.focus of
        OnWidget path ->
            let editable = [p | p <- widgetsSelected path, Just t <- [leafAt p], t.editable]
             in if null editable
                    then w{notice = Message.nothingToCut, pending = noPending}
                    else foldl (\acc p -> alterText root p clear acc) copiedWidgets editable
        _ -> w
    onWidgetKey path = case (key, modifiers) of
        (KEsc, []) -> w{extending = False, widgetAnchor = if w.extending then w.widgetAnchor else Nothing}
        (KEnter, []) -> edit path toggleCollapse
        (KChar 'k', [MCtrl]) -> (visit root (enterPath path) w){focus = enter path}
        (KChar 'j', [MCtrl]) -> w{focus = OnWidget (take (length path - 1) path)}
        (KChar c, []) | Just direction <- directionOf c -> w{focus = OnWidget (fromMaybe path (neighbour (length path) direction path root)), widgetAnchor = if w.extending then w.widgetAnchor else Nothing}
        _ -> w
    enter path = case widgetAt path root of
        Just (Leaf _) -> InText path
        _ -> OnWidget (enterPath path)
    enterPath path = case widgetAt path root of
        Just (Branch grid) | first : _ <- grid.rows -> path <> [fromMaybe (Coordinates first.key 0) (rememberedIn path grid)]
        _ -> path
    rememberedIn path grid = case Map.lookup path w.remembered of
        Just found@(Coordinates identity _) | isJust (rowIndex identity grid) -> Just found
        _ -> Nothing
    inText path text = case (w.mode, key, modifiers) of
        (_, KChar 'j', [MCtrl]) -> (w{focus = OnWidget path}, Nothing)
        (Insert, KEsc, []) -> ((edit path (editedBy leaveInsert)){mode = Normal}, Nothing)
        (Normal, KEsc, []) | w.extending -> (w{extending = False, pending = noPending}, Nothing)
        (Insert, KEnter, []) -> (w{texts = Map.delete path w.texts}, Just (contents text.widget))
        (Insert, KEnter, [MAlt]) -> (edit path (editedBy (typeText "\n")), Nothing)
        (Insert, KBS, []) -> (edit path (editedBy backspace), Nothing)
        (Insert, KBS, [held]) | held `elem` [MCtrl, MAlt] -> (edit path (editedBy (erasedTo beforeWord)), Nothing)
        (Insert, KChar 'w', [MCtrl]) -> (edit path (editedBy (erasedTo beforeWord)), Nothing)
        (Insert, KChar 'u', [MCtrl]) -> (edit path (editedBy (erasedTo (Text.dropWhileEnd (/= '\n')))), Nothing)
        (Insert, KChar c, []) -> (edit path (editedBy (typeText (Text.singleton c))), Nothing)
        (Insert, _, []) | Just motion <- cursorMotion -> (edit path (moveCursor (layoutWidth leafWidth text.widget) motion), Nothing)
        (Insert, _, _) -> (w, Nothing)
        (_, _, _) -> (normal path text, Nothing)
    cursorMotion = case key of
        KLeft -> Just LeftChar
        KRight -> Just RightChar
        KUp -> Just UpLine
        KDown -> Just DownLine
        KHome -> Just LineStart
        KEnd -> Just LineEnd
        _ -> Nothing
    edit path f = alterText root path f w
    normal path text =
        let key' = normalKey
            leaf f = (edit path f){pending = noPending}
            change = leaf . editedBy
            perform = \case
                OtherKey _ _ -> w{pending = noPending}
                RepeatFind _ _ _ -> w{pending = noPending}
                RepeatCommand -> w{pending = noPending}
                JoinLines -> change joinLines
                Collapse opposite -> leaf (collapseTo (if opposite then LeftEdge else RightEdge))
                StartInsert insertion -> (change (startInsert insertion)){mode = if text.widget.editable then Insert else w.mode, extending = w.extending && not text.widget.editable}
                Copy -> (leaf id){register = copySelection text}
                CopyLines -> (leaf id){register = copyLines text}
                Cut -> (change cut){register = copySelection text}
                CutLines -> (change cutLines){register = copyLines text}
                PasteAfter -> change (pasteAfter w.register)
                PasteBefore -> change (pasteBefore w.register)
                ToggleSelect -> (leaf id){extending = not w.extending}
                Substitute -> (change substitute){register = if text.widget.editable then copySelection text else w.register, mode = if text.widget.editable then Insert else w.mode, extending = w.extending && not text.widget.editable}
                SubstituteLines -> (change substituteLines){register = if text.widget.editable then copyLines text else w.register, mode = if text.widget.editable then Insert else w.mode, extending = w.extending && not text.widget.editable}
                FirstWidget -> goToEnd True path
                ToAnswered -> w{pending = noPending}
                LastWidget -> goToEnd False path
                Undo -> (leaf id){notice = Message.undoNotYet}
                Redo -> (leaf id){notice = Message.redoNotYet}
                (Move motion count opposite) ->
                    let (text', moved) = move (layoutWidth leafWidth text.widget) w.extending opposite motion count text
                        stepped = (edit path (const text')){pending = noPending}
                     in case (moved, directionOfMotion motion, wordMotion motion) of
                            (False, Just direction, _) | w.extending, crossable motion -> beginStraddle direction path text motion opposite stepped
                            (False, Just direction, True) | not opposite -> crossingWords direction path stepped motion count opposite
                            (False, Just direction, False) -> crossing direction path text stepped
                            _ -> stepped
         in case feed w.pending key' modifiers of
                Typing pending -> w{pending}
                Cancelled -> w{pending = noPending}
                Run (OtherKey _ _) -> w{pending = noPending}
                Run (RepeatFind backwards count alt) -> case w.lastFind of
                    Just (find, wanted, opposite) -> let again = Move (Seek (if backwards then Find (not find.forward) find.till else find) wanted) count (opposite /= alt) in (perform again){lastCommand = Just again}
                    Nothing -> w{pending = noPending}
                Run RepeatCommand -> maybe w{pending = noPending} perform w.lastCommand
                Run command ->
                    (perform command)
                        { lastCommand = Just command
                        , lastFind = case command of
                            Move (Seek find wanted) _ opposite -> Just (find, wanted, opposite)
                            _ -> w.lastFind
                        }
    straddleKey st path text
        | key == KEsc && null modifiers = (if w.extending then w{extending = False, pending = noPending} else unstraddled root w{pending = noPending}, Nothing)
        | otherwise = case feed w.pending normalKey modifiers of
            Typing pending -> (w{pending}, Nothing)
            Cancelled -> (w{pending = noPending}, Nothing)
            Run (Move motion count _) | w.extending -> (straddleMove st path text motion count, Nothing)
            Run ToggleSelect -> (w{extending = not w.extending, pending = noPending}, Nothing)
            Run Copy -> (copiedSpan st, Nothing)
            Run CopyLines -> (copiedSpan st, Nothing)
            Run Cut -> (cutSpan st, Nothing)
            Run CutLines -> (cutSpan st, Nothing)
            Run Substitute -> (substitutedSpan st, Nothing)
            Run SubstituteLines -> (substitutedSpan st, Nothing)
            _ -> handleKey' root width height key modifiers (unstraddled root w)
    straddleMove st path text motion count =
        let activeEdge = if st.forward then RightEdge else LeftEdge
            (text', moved) = move (layoutWidth (leafWidthAt path) text.widget) True (edgeOfMove motion False /= activeEdge) motion count text
         in if moved
                then (alterText root path (const text') w){pending = noPending}
                else case directionOfMotion motion of
                    Just direction | crossable motion -> growOrShrink st path text motion direction
                    _ -> w{pending = noPending}
    growOrShrink st path text motion direction = case neighbour maxBound direction path root of
        Nothing -> w{pending = noPending}
        Just target
            | (direction == South) == st.forward -> (alterText root target (entering st.forward direction motion (leafWidthAt target) (cursorX (layoutWidth (leafWidthAt path) text.widget) (if st.forward then lastPlace text else firstPlace text) text)) w){focus = InText target, pending = noPending}
            | target == st.anchor -> (alterText root target (\t -> t{state = t.state{selection = if st.forward then Selection st.anchorGap (leafLength t.widget) else Selection 0 st.anchorGap}}) (foldl (\acc p -> alterText root p resetSelection acc) w (straddleLeaves root w st))){straddle = Nothing, focus = InText target, pending = noPending}
            | otherwise -> (alterText root target (\t -> t{state = t.state{selection = Selection 0 (leafLength t.widget), visited = True}}) (alterText root path resetSelection w)){focus = InText target, pending = noPending}
    beginStraddle direction path text motion opposite stepped =
        let other = if edgeOfMove motion opposite == RightEdge then text.state.selection.start else text.state.selection.end
            st = Straddle{anchor = path, anchorGap = other, forward = direction == South}
            x = cursorX (layoutWidth leafWidth text.widget) (if direction == North then firstPlace text else lastPlace text) text
         in case neighbour maxBound direction path root of
                Nothing -> stepped
                Just target -> (alterText root target (entering st.forward direction motion (leafWidthAt target) x) w){straddle = Just st, focus = InText target, pending = noPending}
    entering forward' direction motion targetWidth x into =
        let char = (enteredFrom direction targetWidth x into).state.selection
            vertical = motion == DownLine || motion == UpLine
            gap
                | vertical = if forward' then char.end else char.start
                | otherwise = fromMaybe (if forward' then 0 else leafLength into.widget) (enteringStop motion (flatten (shownLines into.widget)))
         in into{state = into.state{selection = if forward' then Selection 0 gap else Selection gap (leafLength into.widget), wanted = if vertical then Just x else Nothing, visited = True}}
    spanText st = Text.intercalate "\n\n" [maybe "" part (textAt root p w) | p <- straddleLeaves root w st]
      where
        part t = if t.state.selection.start == 0 && t.state.selection.end >= leafLength t.widget then contents t.widget else selectionContents t
    copiedSpan st = w{register = Register (spanText st) False, pending = noPending}
    cutSpan st =
        let leaves = straddleLeaves root w st
            cuttable = [p | p <- leaves, Just t <- [leafAt p], t.editable]
            done = foldl (\acc p -> alterText root p (editedBy cut) acc) w cuttable
         in case (cuttable, leaves) of
                (_ : _, firstPath : _) -> unstraddled root done{straddle = Just st, focus = InText firstPath, register = Register (spanText st) False, pending = noPending}
                _ -> w{notice = Message.nothingToCut, pending = noPending}
    substitutedSpan st =
        let cutAll = cutSpan st
         in case cutAll.focus of
                InText firstPath | Just t <- leafAt firstPath, t.editable -> (alterText root firstPath (editedBy (startInsert AtCursor)) cutAll){mode = Insert, extending = False}
                _ -> cutAll
    goToEnd first path = case path of
        [] -> w{pending = noPending}
        _ ->
            let parent = init path
                siblings = case widgetAt parent root of
                    Just (Branch grid) -> grid.rows
                    _ -> []
                target = if first then fmap (\r -> Coordinates r.key 0) (listToMaybe siblings) else fmap (\r -> Coordinates r.key 0) (listToMaybe (reverse siblings))
                targetPath = fmap (\t -> parent <> [t]) target
             in case (w.focus, targetPath) of
                    (_, Nothing) -> w{pending = noPending}
                    (InText _, Just p) | Just (Leaf _) <- widgetAt p root -> (visit root p w){focus = InText p, pending = noPending}
                    (_, Just p) -> w{focus = OnWidget p, pending = noPending}
    crossingWords direction path stepped motion count opposite = case neighbour maxBound direction path root of
        Just target ->
            (alterText root target (\t -> let size = Text.length (flatten (shownLines t.widget)); from = if direction == South then Selection 0 0 else Selection size size in fst (move (layoutWidth (leafWidthAt target) t.widget) w.extending opposite motion count t{state = t.state{selection = from, visited = True}})) stepped){focus = InText target}
        Nothing -> stepped
    crossing direction path text stepped = case neighbour maxBound direction path root of
        Just target -> (alterText root target (enteredFrom direction (leafWidthAt target) (cursorX (layoutWidth leafWidth text.widget) (if direction == North then firstPlace text else lastPlace text) text)) stepped){focus = InText target}
        Nothing -> stepped
    leafWidth = leafWidthAt (focusPath w.focus)
    leafWidthAt path = maybe width (.rectangle.width) (placedAt path tree placedTree)

-- | Keeps of the text before the cursor what the function does.
erasedTo :: (Text -> Text) -> Edit
erasedTo keeping (text, selection) = retype (Text.length before - Text.length (keeping before)) "" (text, selection)
  where
    before = Text.take selection.end text

-- | The text without its last word, or run of other characters, and the blanks after it.
beforeWord :: Text -> Text
beforeWord text = maybe "" (\(_, final) -> Text.dropWhileEnd (\c -> not (isSpace c) && inWord c == inWord final) trimmed) (Text.unsnoc trimmed)
  where
    trimmed = Text.dropWhileEnd isSpace text
    inWord c = isAlphaNum c || c == '_' || c == '\''

directionOf :: Char -> Maybe Direction
directionOf = \case
    'h' -> Just West
    'l' -> Just East
    'k' -> Just North
    'j' -> Just South
    _ -> Nothing

crossable :: Motion -> Bool
crossable motion = motion == DownLine || motion == UpLine || wordMotion motion

wordMotion :: Motion -> Bool
wordMotion = \case
    NextWordStart -> True
    PrevWordStart -> True
    NextWordEnd -> True
    PrevWordEnd -> True
    _ -> False

directionOfMotion :: Motion -> Maybe Direction
directionOfMotion = \case
    NextWordStart -> Just South
    PrevWordStart -> Just North
    NextWordEnd -> Just South
    PrevWordEnd -> Just North
    LeftChar -> Just West
    RightChar -> Just East
    UpLine -> Just North
    DownLine -> Just South
    _ -> Nothing

neighbour :: Int -> Direction -> Path -> Widget -> Maybe Path
neighbour depth direction path root = listToMaybe (mapMaybe try (reverse (zip (inits path) path)))
  where
    try (parent, Coordinates identity c) = case widgetAt parent root of
        Just (Branch grid) | Just r <- rowIndex identity grid -> (\next -> descended depth direction root (parent <> [next])) <$> step grid r c
        _ -> Nothing
    step grid r c = case direction of
        West | c > 0 -> Just (coordinatesOf grid r (c - 1))
        East | c < rowLength grid r - 1 -> Just (coordinatesOf grid r (c + 1))
        North | r > 0 -> Just (coordinatesOf grid (r - 1) (max 0 (min c (rowLength grid (r - 1) - 1))))
        South | r < length grid.rows - 1 -> Just (coordinatesOf grid (r + 1) (max 0 (min c (rowLength grid (r + 1) - 1))))
        _ -> Nothing

coordinatesOf :: Grid -> Int -> Int -> Coordinates
coordinatesOf grid r c = Coordinates (maybe (Number r) (.key) (grid.rows !? r)) c

descended :: Int -> Direction -> Widget -> Path -> Path
descended depth direction root = go
  where
    go p = case widgetAt p root of
        Just (Branch grid) | length p < depth, not (null grid.rows) -> go (p <> [edgeOf grid])
        _ -> p
    edgeOf grid = case direction of
        North -> coordinatesOf grid (length grid.rows - 1) 0
        West -> coordinatesOf grid 0 (max 0 (rowLength grid 0 - 1))
        _ -> coordinatesOf grid 0 0

rowLength :: Grid -> Int -> Int
rowLength grid r = maybe 0 (length . (.widgets)) (grid.rows !? r)

enteredFrom :: Direction -> Int -> Int -> Cursored -> Cursored
enteredFrom direction width x into = case direction of
    South -> enterRow (layoutWidth width into.widget) True x into
    North -> enterRow (layoutWidth width into.widget) False x into
    East -> into{state = into.state{selection = characterAt (flatten (shownLines into.widget)) 0, visited = True}}
    West -> into{state = into.state{selection = characterAt (flatten (shownLines into.widget)) (max 0 (lineLength (shownLines into.widget) 0 - 1)), visited = True}}

data Change = Scrolled Path (Maybe Scroll) | TopRow Path Int

-- | How much of what the cursor is on has to be in sight.
data Extent = All | Any
    deriving (Eq)

-- | The window with its scrolls changed as little as they can be to show the cursor: all of the widget it is on or of the selection, if there is room, or else the end of the selection that moved last.
reveal :: Widget -> Int -> Int -> Window -> Window
reveal = showing All

-- | The window as it is scrolled, if some of the widget that the cursor is on is in sight, or the end of the selection that moved last, and else with its scrolls changed as little as they can be for that.
inSight :: Widget -> Int -> Int -> Window -> Window
inSight = showing Any

showing :: Extent -> Widget -> Int -> Int -> Window -> Window
showing extent root width height original = foldl apply w (fst (go tree placed [] (focusPath w.focus)))
  where
    w = normalised root original
    tree = seen w root
    placed = arrange width height tree
    scrolled = scrollLines w.scrollOffsets tree placed
    inTextHere = case w.focus of
        InText _ -> True
        OnWidget _ -> False
    apply acc = \case
        Scrolled path to -> acc{scrollOffsets = Map.alter (const to) path acc.scrollOffsets}
        TopRow path row
            | Just current <- textAt root path acc, current.state.topRow == row -> acc
            | otherwise -> alterText root path (\e -> e{state = e.state{topRow = row}}) acc
    go :: Widget -> Placed -> Path -> Path -> ([Change], (Int, Int))
    go widget placed' walked path = case (widget, placed'.body) of
        (Leaf text, PlacedLeaf laid)
            | null path
            , inTextHere ->
                let e = Cursored text (cursorOf text (Map.lookup walked w.texts))
                    wholeSelection = (fst (spanAt e laid (firstPlace e)), snd (spanAt e laid (lastPlace e)))
                    (yStart, yEnd)
                        | extent == All, snd wholeSelection - fst wholeSelection < height = wholeSelection
                        | otherwise = spanAt e laid (leadingPlace w e)
                    visible = placed'.rectangle.height
                    scroll'
                        | yStart < e.state.topRow = yStart
                        | yEnd >= e.state.topRow + visible = max yStart (yEnd - visible + 1)
                        | otherwise = e.state.topRow
                    firstRow = if yStart == headingRows text then 0 else yStart
                 in ([TopRow walked scroll'], (firstRow - scroll', yEnd - scroll'))
        (Branch grid, PlacedGrid _ children _ _)
            | step@(Coordinates identity c) : rest <- path
            , Just i <- rowIndex identity grid
            , Just r <- grid.rows !? i
            , Just child <- r.widgets !? c
            , Just placedChild <- (children !? i) >>= (!? c) ->
                let (changes, (top, bottom)) = go child placedChild (walked <> [step]) rest
                    y0 = placedChild.rectangle.top + top
                    y1 = placedChild.rectangle.top + bottom
                    visible = placed'.rectangle.height
                    anyWillDo = extent == Any || y1 - y0 + 1 > visible
                    current = Map.findWithDefault 0 walked scrolled
                    scroll'
                        | not grid.scrolls = 0
                        | anyWillDo = if y1 < current then y0 else if y0 >= current + visible then y1 - visible + 1 else current
                        | y0 < current = y0
                        | y1 >= current + visible = y1 - visible + 1
                        | otherwise = current
                 in (changes <> [Scrolled walked (scrollTo grid placed' scroll') | grid.scrolls], (y0 - scroll', y1 - scroll'))
        _ -> ([], (0, placed'.rectangle.height - 1))

-- | The place of the end of the selection that moved last, or where typing goes.
leadingPlace :: Window -> Cursored -> Pos
leadingPlace w e
    | e.state.selection.start == e.state.selection.end = insertionPlace e
    | w.leading == LeftEdge = firstPlace e
    | otherwise = lastPlace e

-- | The first and last of a text's rows that show what is at the place: more than one if that is a picture.
spanAt :: Cursored -> [LaidLine] -> Pos -> (Int, Int)
spanAt e laid (Pos r c) = case laid !? r of
    Just line | isJust line.picture -> (top, top + length line.displayRows - 1)
    line -> let row = top + fst (locate (maybe [] (.displayRows) line) c) in (row, row)
  where
    top = headingRows e.widget + sum [length l.displayRows | l <- take r laid]

normalised :: Widget -> Window -> Window
normalised root w = w{focus = focus', indices = found, texts = present w.texts, remembered = present w.remembered, scrollOffsets = present w.scrollOffsets}
  where
    present :: Map Path v -> Map Path v
    present = Map.filterWithKey (\at _ -> isJust (widgetAt at root))
    (path, found, atLeaf) = clampPath root (focusPath w.focus) w.indices
    focus' = if atLeaf && isInText then InText path else OnWidget path
    isInText = case w.focus of
        InText _ -> True
        OnWidget _ -> False

clampPath :: Widget -> Path -> [Int] -> (Path, [Int], Bool)
clampPath = go [] []
  where
    go prefix indexed widget wanted hinted = case (widget, wanted) of
        (Branch grid, Coordinates identity c : rest)
            | not (null grid.rows)
            , let i = fromMaybe (max 0 (min (length grid.rows - 1) (fromMaybe 0 (listToMaybe hinted)))) (rowIndex identity grid)
            , Just r <- grid.rows !? i
            , not (null r.widgets)
            , let c' = max 0 (min (length r.widgets - 1) c)
            , Just child <- r.widgets !? c' ->
                go (prefix <> [Coordinates r.key c']) (indexed <> [i]) child rest (drop 1 hinted)
        (Leaf _, _) -> (prefix, indexed, True)
        _ -> (prefix, indexed, False)

-- | What the window looks like in a rectangle of the size, with what the app asks of that look beside it: all found from one arrangement of the widgets, which is the costly part.
data Frame = Frame
    { rows :: [[Span]]
    , areas :: [(Path, Rectangle)]
    , scrolled :: Maybe (Int, Int, Int)
    -- ^ How far the window's scrolling grid has scrolled, how tall it shows, and how tall its content is.
    , cursor :: Maybe (Int, Int)
    -- ^ Where the terminal's own cursor goes, which is at the end of what is typed in a text, when the window is inserting.
    , pictures :: [(Text, Rectangle)]
    -- ^ Where the pictures in its texts are, by their names, those that are at all in view; rows of them may be out of it.
    }

-- | How the window draws the widget at the path, for a widget that paints itself over the window: it is as focused as the window is (`unfocused`).
highlightAt :: Widget -> Window -> Path -> Highlight
highlightAt root w = highlightOf (lookOf root w Map.empty)

lookOf :: Widget -> Window -> Map Path Int -> Look
lookOf root w = Look w.focus w.active (w.mode == Insert) (w.selections && hasWidgets root) (maybe [] (straddleLeaves root w) w.straddle) (coveredLeaves root w) w.texts w.remembered

hasWidgets :: Widget -> Bool
hasWidgets = \case
    Leaf _ -> True
    Branch grid -> any (any hasWidgets . (.widgets)) grid.rows

-- | What a window shows when drawn in the size, and the places on it.
frame :: Widget -> Int -> Int -> Window -> Frame
frame root width height original = Frame{rows, areas = [(path, area) | (path, _, area) <- placedWidgets], scrolled = scrollOf offsets tree placed, cursor = cursorAt, pictures = picturesIn}
  where
    w = normalised root original
    tree = seen w root
    placed = arrange width height tree
    offsets = scrollLines w.scrollOffsets tree placed
    rows = take height (drawWidget (lookOf root w offsets) [] tree placed <> repeat (blank width))
    placedWidgets = areasOf offsets (0, 0) [] tree placed
    picturesIn =
        [ (name, Rectangle (area.left + text.gutter) y (layoutWidth area.width text) tall)
        | (path, Leaf text, area) <- placedWidgets
        , (name, tall, y) <- pictureRows text (cursorOf text (Map.lookup path w.texts)) area
        , y + tall > 0 && y < height
        ]
    pictureRows text state area = [(name, tall, y) | (Just (name, tall), y) <- zip (map (.picture) laid) starts]
      where
        laid = laidFor (layoutWidth area.width text) text
        starts = scanl (+) (area.top + headingRows text - state.topRow) (map (length . (.displayRows)) laid)
    cursorAt = case w.focus of
        InText path
            | w.active
            , Just (Leaf text) <- widgetAt path tree
            , let e = Cursored text (cursorOf text (Map.lookup path w.texts))
            , w.mode == Insert || e.state.selection.start == e.state.selection.end
            , Just area <- areaAt offsets path tree placed ->
                let Pos r c = insertionPlace e
                    rowsAt = rowsOfLine (layoutWidth area.width text) text
                    (rowIndex', x) = locate (rowsAt r) c
                    y = headingRows text + sum [length (rowsAt i) | i <- [0 .. r - 1]] + rowIndex' - e.state.topRow
                 in Just (area.left + text.gutter + x, area.top + y)
        _ -> Nothing

-- | The window drawn in a rectangle of the given size, and where its widgets are.
drawWindow :: Widget -> Int -> Int -> Window -> ([[Span]], [(Path, Rectangle)])
drawWindow root width height original = (f.rows, f.areas)
  where
    f = frame root width height original

-- | How far the window's scrolling grid has scrolled, how tall it shows, and how tall its content is.
windowScroll :: Widget -> Int -> Int -> Window -> Maybe (Int, Int, Int)
windowScroll root width height w = scrollOf (scrollLines w.scrollOffsets tree placed) tree placed
  where
    tree = seen w root
    placed = arrange width height tree

-- | The window as it is drawn when the cursor is in it only if the flag says so: otherwise its cursor and selections are dimmed.
unfocused :: Bool -> Window -> Window
unfocused focused w = w{active = w.active && focused}

-- | Whether the window is in insert mode.
inserting :: Window -> Bool
inserting w = w.mode == Insert

-- | How many rows the key scrolls the window by, at the height, if it does: while text is typed, only Page Up and Page Down do, as what is held with Control is the text's.
scrollingKey :: Int -> Key -> [Modifier] -> Window -> Maybe Int
scrollingKey height key modifiers w = case (key, modifiers) of
    (KPageDown, []) -> Just page
    (KPageUp, []) -> Just (-page)
    _ | inserting w -> Nothing
    (KChar 'e', [MCtrl]) -> Just 1
    (KChar 'y', [MCtrl]) -> Just (-1)
    (KChar 'd', [MCtrl]) -> Just half
    (KChar 'u', [MCtrl]) -> Just (-half)
    (KChar 'f', [MCtrl]) -> Just page
    (KChar 'b', [MCtrl]) -> Just (-page)
    _ -> Nothing
  where
    half = max 1 (height `div` 2)
    page = max 1 (height - 2)

-- | The window with its scrolling grid scrolled by that many rows, until the grid's last line is the first in sight. The cursor stays where it is until that is out of sight, and is then pushed along at the edge, as vim's `^E` and `^Y` do, which ends inserting.
scroll :: Widget -> Int -> Int -> Int -> Window -> Window
scroll root width height rows original = case scrollingGrid [] tree placed of
    Just (path, grid, scrolling)
        | PlacedGrid contentHeight _ _ _ <- scrolling.body
        , let current = Map.findWithDefault 0 path (scrollLines w.scrollOffsets tree placed)
        , let target = max 0 (min (endOf grid contentHeight - 1) (current + rows))
        , target /= current ->
            inSight root width height (alongWith path w{scrollOffsets = Map.alter (const (scrollTo grid scrolling target)) path w.scrollOffsets})
    _ -> w
  where
    w = original{pending = noPending, notice = ""}
    tree = seen w root
    placed = arrange width height tree
    alongWith path x
        | not (isOut path x) = x
        | inserting x = (pushed path (fst (press root width height KEsc [] x))){lastCommand = x.lastCommand, draft = (,) typedIn . (.state.selection) <$> textAt root typedIn x}
        | otherwise = (pushed path x){lastCommand = x.lastCommand, draft = x.draft}
      where
        typedIn = focusPath x.focus
    pushed path x
        | isOut path x, not (unmoved x next) = pushed path next
        | otherwise = x
      where
        next = fst (press root width height (KChar (if rows > 0 then 'j' else 'k')) [MAlt | InText _ <- [x.focus], x.leading /= (if rows > 0 then RightEdge else LeftEdge)] x)
    isOut path x = case cursorRows root width height path x of
        Just (page, (first, final)) -> if rows > 0 then final < page.top else first >= page.top + page.height
        Nothing -> False

-- | Where the scrolling grid at the path is in the window, and the first and last rows of what the cursor is on, if that is in the grid.
cursorRows :: Widget -> Int -> Int -> Path -> Window -> Maybe (Rectangle, (Int, Int))
cursorRows root width height path w
    | path `isPrefixOf` focusPath w.focus = (,) <$> area path <*> (rowsIn =<< area (focusPath w.focus))
    | otherwise = Nothing
  where
    tree = seen w root
    placed = arrange width height tree
    area at = areaAt (scrollLines w.scrollOffsets tree placed) at tree placed
    rowsIn rectangle = case (w.focus, widgetAt (focusPath w.focus) tree) of
        (InText at, Just (Leaf text)) ->
            let e = Cursored text (cursorOf text (Map.lookup at w.texts))
                (first, final) = spanAt e (laidFor (layoutWidth rectangle.width text) text) (leadingPlace w e)
             in Just (rectangle.top - e.state.topRow + first, rectangle.top - e.state.topRow + final)
        (OnWidget _, Just _) -> Just (rectangle.top, rectangle.top + rectangle.height - 1)
        _ -> Nothing

scrollingGrid :: Path -> Widget -> Placed -> Maybe (Path, Grid, Placed)
scrollingGrid path widget placed = case (widget, placed.body) of
    (Branch grid, PlacedGrid _ children _ _)
        | grid.scrolls -> Just (path, grid, placed)
        | otherwise -> listToMaybe (mapMaybe (\(r, ps) -> listToMaybe (mapMaybe (\(j, (w, p)) -> scrollingGrid (path <> [Coordinates r.key j]) w p) (zip [0 ..] (zip r.widgets ps)))) (zip grid.rows children))
    _ -> Nothing

-- | Where the terminal's own cursor goes, in the window: at the cursor of the text, when the window is inserting.
cursorPlace :: Widget -> Int -> Int -> Window -> Maybe (Int, Int)
cursorPlace root width height = (.cursor) . frame root width height

-- | What a key put in the window's register, if it did: what was copied or cut.
copiedBetween :: Window -> Window -> Maybe Text
copiedBetween before after
    | after.register.text /= before.register.text && not (Text.null after.register.text) = Just after.register.text
    | otherwise = Nothing

-- | Whether the cursor is where it was: on the same widget or in the same text, with the same selection.
unmoved :: Window -> Window -> Bool
unmoved before after = before.focus == after.focus && selectionOf before == selectionOf after
  where
    selectionOf w = (.selection) <$> Map.lookup (focusPath w.focus) w.texts
