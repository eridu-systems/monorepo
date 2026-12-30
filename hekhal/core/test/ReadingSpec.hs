-- | Tests of the cursor in a view: where keys take it, what is copied, and what is seen of it. What it is on is told by copying it.
module ReadingSpec (tests) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Dub.Key (Key (..), Modifier (..))
import GHC.Generics (Generic)
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Layout.Document (baseStyle, lineHeight)
import Hekhal.Internal.Native (Phase (..))
import Hekhal.Internal.Place (changed)
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Reading
import Hekhal.Internal.Shape (Fonts, offsets)
import Hekhal.LogRow (logRow)
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), Style (..), inWindow, written)
import Hekhal.Widget (Button (..), Change, Checkbox (..), Editable (..), Flow (..), List (..), Place, Row (..), Share (..), Some (..), Widget, Words (..), action, each, markdown, ($=), ($~))
import Hekhal.Widget qualified as Widget
import Pages
import Test.QuickCheck qualified as QuickCheck
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit
import Test.Tasty.QuickCheck qualified as Tasty.QuickCheck

data Count = Count {count :: Int, isDone :: Bool}
    deriving (Eq, Generic)

instance Widget (Place Count) where
    shown it = Some (Words (Text.show (Place.now it.count)))
    actions it = action "count" [it.count $~ (+ 1)]

newtype Counts = Counts {counts :: [Count]}
    deriving (Eq, Generic)

instance Widget (Place Counts) where
    shown page = Some (each page.counts)

-- | A sentence with something to check in it.
data Sentence = Sentence {start, end :: Text, isTrue :: Bool, times :: Int}
    deriving (Eq, Generic)

instance Widget (Place Sentence) where
    shown it = Some [Some (Flow (Words (Place.now it.start), Checkbox it.isTrue, Words (Place.now it.end)))]
    actions it = action "count" [it.times $~ (+ 1)]

-- | A log's last row, where the next one is written.
data Writing = Writing {author, draft :: Text, sent :: [Text]}
    deriving (Eq, Show, Generic)

instance Widget (Place Writing) where
    shown it = Some [thing (logRow (Words (Place.now it.author)) (Just (Clock (TimeOfDay 14 30 0))) (Editable it.draft))]
    actions it = action "send" [it.sent $~ (<> [Place.now it.draft]), it.draft $= ""]

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Reading"
        [ HUnit.testCase "the cursor begins on the first value, and j and k go from value to value" $
            map (cursor . (`keys` some ["**one**", "two", "three"])) ["", "j", "2j", "jjjk"] @?= ["**one**", "two", "three", "two"]
        , HUnit.testCase "a selection of values is copied as their Markdown" $
            cursor (keys "dj" (some ["**one**", "two", "three"])) @?= "**one**\n\ntwo"
        , HUnit.testCase "ctrl k goes into the text, and ctrl j out" $ do
            let inside = into (some ["one two three"])
            map (cursor . (`keys` inside)) ["", "e", "w", "ft", "$", "de", "dee,"] @?= ["o", "ne", "ne ", "ne t", "ne two three", "one", "o"]
            cursor (fst (press none Press (KChar 'j') [MCtrl] inside)) @?= "one two three"
        , HUnit.testCase "l and h go from a control to what is beside it, without a stop between them" $ do
            let row = into (start (fixed (Flow (Button "Shut the door" [], Button "Leave it" [], Words "or not"))))
            map (cursor . (`keys` row)) ["", "l", "ll", "lll", "lllhh", "lllhhh"] @?= ["Shut the door", "Leave it", "o", "r", "Leave it", "Shut the door"]
        , HUnit.testCase "words and selections go on into the next text" $ do
            let inside = into (some ["one two", "", "three *four*"])
            map (cursor . (`keys` inside)) ["eee", "eeee", "deee", "dG", "eeeE"] @?= ["three", " four", "one two\n\nthree", "one two\n\nthree *four*", " two"]
            snd (press none Press (KChar 'C') [] (keys "e" inside)) @?= Copied "one two\n"
        , HUnit.testCase "j and k keep to a column" $
            map (cursor . (`keys` into (some ["abcdef", "x", "abcdef"]))) ["llll", "llllj", "lllljj", "$jjj"] @?= ["e", "x", "e", "f"]
        , HUnit.testCase "holding d selects until it is let go" $ do
            let held = keys "e" (fst (press none Press (KChar 'd') [] (into (some ["one two"]))))
                let_go = fst (press none Release (KChar 'd') [] held)
            map cursor [held, let_go, keys "e" let_go] @?= ["one", "one", " two"]
        , HUnit.testCase "the cursor stays on its value as others come and go" $ do
            let on = keys "jj" (some ["one", "two", "three", "four"])
            map (\now -> cursor (showing (messages now) on)) [["zero", "one", "two", "three"], ["one", "two", "four"], ["one"], ["one", "two", "3", "four"]] @?= ["three", "four", "one", "3"]
        , HUnit.testCase "a cursor that was kept is at the end of a text that is shorter by now" $ do
            let kept = cursorOf (keys "ww" (into (some ["one two three"])))
            fmap (\there -> (cursor there, cursor (keys "h" there))) (kept >>= (`withCursor` some ["one"])) @?= Just ("", "e")
        , HUnit.testCase "the cursor is in sight, and what it is on is under glass" $ do
            let long = some (map Text.show [1 .. 40 :: Int])
            map reversed [long, keys "20j" long, scrolledBy 20 20 (20 * line) long, keys "G" long, keys "Ggg" long] @?= [["1"], ["21"], ["21"], ["40"], ["1"]]
            reversed (keys "ll" (into (some ["abcdef"]))) @?= ["c"]
        , HUnit.testCase "at the end the text is followed as it grows" $ do
            let end = keys "G" (some (map Text.show [1 .. 40 :: Int]))
            last (texts (showing (messages (map Text.show [1 .. 50 :: Int])) end)) @?= "50"
        , HUnit.testCase "a key does something to the thing that the cursor is on, as it is by then" $ do
            let counters numbers = wholeOf (Counts [Count number False | number <- numbers])
                plus = press (named "count") Press (KChar '+') []
                on = keys "j" (start (counters [1, 5]))
            map (\now -> let (counted, answer) = plus now in (answer, cursor counted)) [on, fst (plus on), into on, showing (counters [5]) on, showing (counters [0, 1, 5]) on] @?= [(Taken, "6"), (Taken, "7"), (Taken, "6"), (Taken, "6"), (Taken, "6")]
            snd (press (named "discount") Press (KChar '-') [] on) @?= Unused
        , HUnit.testCase "among words a thing is as one letter, and what is done there is done to it, or else to what it is in" $ do
            let sentence = into (start (wholeOf (Sentence "It is" "so." False 0)))
                enter called = fst . press (named called) Press KEnter []
                on = keys "lllll" sentence
            map (cursor . (`keys` sentence)) ["llll", "lllll", "llllll", "llllllh", "llllllhh", "lllldl", "lllldlh", "lllldlhl"] @?= ["s", "☐", "s", "☐", "s", "s  ☐", "is  ☐", "is  ☐  s"]
            cursor (fst (press none Press (KChar 'h') [MAlt] (keys "lllldl" sentence))) @?= "s  "
            map cursor [enter "toggle" on, keys "l" (enter "toggle" on), enter "toggle" (enter "toggle" on)] @?= ["☑", "s", "☐"]
            map (\act -> length (around act)) [on, sentence] @?= [2, 1]
        , HUnit.testCase "a thing in a line that something can be done with looks as a link does, and a whole row doesn't" $ do
            let leads now = [(text, isJust run.lead) | pane <- Map.elems (scene now).panes, (_, Line{runs}) <- written pane, run <- runs, let text = Text.strip run.text, text /= ""]
            map leads [start (wholeOf (Sentence "It is" "so." False 0)), start (wholeOf (Counts [Count 1 False]))] @?= [[("It is", False), ("☐", True), ("so.", False)], [("1", False)]]
        , HUnit.testCase "enter follows a link" $ do
            let row = some ["sent by [lusab](agent:lusab) today"]
                enter = snd . press none Press KEnter []
            map enter [row, into row, keys "ww" (into row), some ["none"]] @?= [Followed "agent:lusab", Taken, Taken, Unused]
            enter (keys "fl" (into row)) @?= Taken
            enter (keys "fll" (into row)) @?= Followed "agent:lusab"
        , HUnit.testCase "l goes to the view beside, and h back to where the cursor was" $ do
            let beside = start (fixed (Row [things ["one", "two"], things ["three", "four", "five"]]))
            map (cursor . (`keys` beside)) ["l", "jl", "jljh", "lj"] @?= ["three", "four", "two", "four"]
            cursor (keys "jlhl" beside) @?= "four"
        , HUnit.testCase "h and l go past what is empty" $ do
            let cells = start (fixed [Row [markdown "a", Some (Words ""), markdown "b"]])
                writing = start (wholeOf (Writing "You" "" []))
            map (cursor . (`keys` into cells)) ["", "l", "ll", "llh", "llhh"] @?= ["a", "", "b", "", "a"]
            map (\typed' -> snd (press none Press (KChar typed') [] writing)) "hl" @?= [Unused, Unused]
        , HUnit.testCase "text to edit is edited where the cursor is, and once it is sent the next is typed" $ do
            let typing' = foldl' (\now (key, held) -> fst (press none Press key held now))
                plainly = map ((,[]) . KChar) :: String -> [(Key, [Modifier])]
                prompt text = enterText (start (wholeOf (Texts [text])))
                texts' = map editedText
            texts' [prompt "main", typing' (prompt "main") (plainly " = x"), typing' (prompt "main") [(KBS, []), (KHome, []), (KChar '(', [])], typing' (prompt "a") [(KEnter, [MAlt]), (KChar 'b', []), (KUp, []), (KChar 'c', [])]]
                @?= map Just ["main", "main = x", "(mai", "ac\nb"]
            let writing = typing' (enterText (start (wholeOf (Writing "You" "main" [])))) (plainly "s")
                sending = fst (press (named "send") Press KEnter [] writing)
            texts' [sending, typing' sending (plainly "!"), typing' writing [(KEnter, []), (KChar '!', [])]] @?= map Just ["", "!", "mains\n!"]
            changed (made sending) (Writing "You" "mains" []) @?= Writing "You" "" ["mains"]
            map (\pressed -> snd (press none Press pressed [] (prompt "a"))) [KUp, KDown, KRight, KTab] @?= replicate 4 Unused
        , HUnit.testCase "text that is typed is in sight as the window gets lower, as over a phone's keyboard" $ do
            let page = wholeOf (Texts (replicate 4 "one" <> ["main"] <> replicate 20 "two"))
                lower = sized 408 (3 * line) (keys "i" (keys "gg4j" (into (sized 408 (12 * line) (start page)))))
            (typing lower, editedText lower) @?= (True, Just "main")
            HUnit.assertBool "it is out of sight" ("main" `elem` texts lower)
        , HUnit.testCase "in text to edit, normal mode's edits are vim's" $ do
            let command = fst (press none Press KEsc [] (enterText (start (wholeOf (Texts ["one two\nthree"])))))
                after' typed' = editedText (keys typed' command)
            map after' ["x", "XV", "kJ", "s!", "kOzero", "Icount "]
                @?= map Just ["one two\nthre", "three\none two", "one two three", "one two\nthre!", "zero\none two\nthree", "one two\ncount three"]
            snd (press none Press (KChar 'i') [] (into (some ["one"]))) @?= Unused
        , HUnit.testCase "h and l go from cell to cell of a table" $
            map (cursor . (`keys` into (some ["| a | b |\n|---|---|\n| c | d |"]))) ["", "l", "j", "jl", "jlh"] @?= ["a", "b", "c", "d", "c"]
        , Tasty.QuickCheck.testProperty "whatever is typed, the cursor is in sight and what it is on can be copied" \isLog ->
            QuickCheck.forAll (QuickCheck.listOf (QuickCheck.elements [["one", "two *three*"], ["a [link](b:c) to"], ["```\nx y\n\nz\n```"], ["| a | b |\n|---|---|\n| c | d |"], [Text.unwords (replicate 40 "word")]])) \parts ->
                QuickCheck.forAll (QuickCheck.listOf (QuickCheck.oneof [(,[]) . KChar <$> QuickCheck.elements "hjklwWeE0$^d,gG;c3%", (,[MCtrl]) . KChar <$> QuickCheck.elements "jkedu", (,[MAlt]) . KChar <$> QuickCheck.elements "hjklwe", pure (KEsc, [])])) \pressed ->
                    let entries = things (concat parts)
                        page = if isLog then fixed (Row (Share 2 (Log mempty mempty entries), Share 1 (List (things ["aside", "other"])))) else fixed (Row (Share 2 entries, Share 1 (things ["aside", "other"])))
                        end = foldl' (\now (key, modifiers) -> fst (press none Press key modifiers now)) (sized 408 ((if isLog then 20 else 10) * line) (start page)) pressed
                        calm = fst (press none Press KEsc [] (fst (press none Press KEsc [] end)))
                        marks = [() | pane <- Map.elems (scene calm).panes, Glass places <- Map.elems pane.items, place <- places, place.top + place.height > pane.frame.scrolled, place.top < pane.frame.scrolled + pane.frame.place.height]
                     in QuickCheck.counterexample (show (cursor end)) (Text.length (cursor end) >= 0 && not (null marks))
        , HUnit.testCase "a click takes a character, and what the mouse is dragged over from there is selected, either way" $ do
            let shown = some ["one", "two", "three"]
                click = aim shown "two" True clicked shown
                drag text end = aim shown text end draggedTo
                letters = Text.filter (/= '\n') . cursor
            map letters [click, drag "one" False click, drag "three" False (drag "one" False click), drag "two" False click] @?= ["o", "onetwo", "ot", "two"]
        , HUnit.testCase "what the mouse selects from row to row is in reading order" $ do
            let page = start (fixed [Row (markdown name, Share 4 (markdown text)) | (name, text) <- [("ann", "one"), ("bob", "two"), ("cat", "three")]])
                from one other = aim page other True draggedTo (aim page one False clicked page)
            map (filter (/= "") . Text.lines . cursor) [from "one" "three", from "ann" "cat", from "ann" "two"] @?= [["one", "bob", "two", "cat", "three"], ["ann", "one", "bob", "two", "cat"], ["ann", "one", "bob", "two"]]
            reversed (from "one" "three") @?= ["one", "bob", "two", "cat", "three"]
        , HUnit.testCase "out of the text of a row, l is for the page, and h is past the time and the name" $ do
            let row = start (wholeOf (Writing "ninshubur" "" []))
                out text = foldl' (\now (key, modifiers) -> fst (press none Press key modifiers now)) (typeIn text (enterText row)) [(KEsc, []), (KChar 'j', [MCtrl])]
            -- an empty text has no width
            [map (\typed' -> snd (press none Press (KChar key) [] (keys typed' (out text)))) ["", "h", "hh"] | text <- ["One.", ""], key <- ['h', 'l']] @?= concat (replicate 2 [[Taken, Taken, Unused], [Unused, Taken, Taken]])
        , HUnit.testCase "typing changes what is shown, and moving the cursor doesn't" $ do
            let row = enterText (start (wholeOf (Texts ["one"])))
                changesBy key = timesChanged (fst (press none Press key [] row)) - timesChanged row
            map changesBy [KChar 'a', KBS, KLeft, KHome] @?= [1, 1, 0, 0]
        , HUnit.testCase "a line break that is selected is seen after its line, but not where something is beside it" $ do
            let wide page = [place.width | pane <- Map.elems (scene (keys "dee" (into (start page)))).panes, Glass (place : _ : _) <- Map.elems pane.items]
                under = wide (fixed [markdown "09", markdown "one"])
                beside = wide (fixed [Row (markdown "09", Share 4 (markdown "one"))])
            HUnit.assertBool (show (under, beside)) (and (zipWith (>) under beside) && length under == 1 && length beside == 1)
        ]
  where
    line = lineHeight fonts (baseStyle 16)
    start page = showing page (sized 408 (10 * line) (reading fonts 16))
    things = map (thing . markdown) :: [Text] -> [Held]
    messages = fixed . things
    none = const Nothing
    named called = listToMaybe . mapMaybe (Map.lookup called) :: [Map Text Change] -> Maybe Change
    some = start . messages
    into = fst . press none Press (KChar 'k') [MCtrl]
    keys typing now = foldl' (\before key -> fst (press none Press (KChar key) [] before)) now (typing :: String)
    -- at the first letter of a line, or at the last
    aim shown text end go = case [inWindow pane area | pane <- Map.elems (scene shown).panes, (_, Line{place = area, runs}) <- written pane, Text.strip (foldMap (.text) runs) == text] of
        area : _ -> go (if end then area.left + area.width - 2 else area.left + 2) (area.top + area.height / 2)
        [] -> error "no such line"
    cursor now = case snd (press none Press (KChar 'c') [] now) of
        Copied text -> text
        other -> Text.show other
    texts now = [Text.strip (foldMap (.text) runs) | pane <- Map.elems (scene now).panes, (_, Line{runs}) <- written pane]
    reversed now = [Text.strip text | pane <- Map.elems (scene now).panes, Glass places <- Map.elems pane.items, (_, Line{place, runs}) <- written pane, let text = Text.concat [covered places place run | run <- runs], not (Text.null text)]
    covered places line' run = Text.pack [character | (character, from, to) <- zip3 (Text.unpack run.text) at (drop 1 at), let middle = run.left + (from + to) / 2, any (\place -> place.top <= line'.top + 1 && place.top + place.height >= line'.top + line'.height - 1 && place.left <= middle && middle <= place.left + place.width) places]
      where
        at = offsets fonts run.style.size run.style run.text
