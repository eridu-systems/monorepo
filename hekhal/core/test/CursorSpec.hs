-- | The terminal's behaviours of the cursor, the selection and the scroll, as tests of the window: what its own tests ("Main" of hekhal) say of a grid of characters, told by what a person types and copies. A key after ~ is with Alt, after ^ with Ctrl, and ! is Escape.
module CursorSpec (tests) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Dub.Key (Key (..), Modifier (..))
import GHC.Generics (Generic)
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Layout.Document (baseStyle, lineHeight)
import Hekhal.Internal.Native (Phase (..))
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Reading
import Hekhal.Internal.Shape (Fonts)
import Hekhal.Internal.Steps qualified as Steps
import Hekhal.LogRow (logRow)
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), written)
import Hekhal.Widget (Editable (..), List (..), Place, Some (..), Widget, markdown)
import Hekhal.Widget qualified as Widget
import Pages
import Test.QuickCheck ((===))
import Test.QuickCheck qualified as QuickCheck
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit
import Test.Tasty.QuickCheck qualified as Tasty.QuickCheck

-- | A text to edit, over what isn't.
data Under = Under {text :: Text, count :: Int}
    deriving (Eq, Generic)

instance Widget (Place Under) where
    shown page = Some (List (Editable page.text, [markdown (Text.show number) | number <- [1 .. Place.now page.count]]))

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Cursor"
        [ Tasty.testGroup "in a text" (inText fonts)
        , Tasty.testGroup "over texts" (overTexts fonts)
        , Tasty.testGroup "among rows" (amongRows fonts)
        , Tasty.testGroup "selecting" (selecting fonts)
        ]

-- | What a person or the world does while something is selected.
data Deed = Drags Double Double | Wheels Double | Types String | Comes | Folds Int
    deriving (Show)

selecting :: Fonts -> [Tasty.TestTree]
selecting fonts =
    [ Tasty.localOption (Tasty.QuickCheck.QuickCheckTests 3000) $
        Tasty.QuickCheck.testProperty "with the mouse, the character that it went down on stays an end of it" $
            QuickCheck.forAll ((,) <$> down <*> QuickCheck.listOf (QuickCheck.frequency [(6, uncurry Drags <$> places), (1, Wheels <$> QuickCheck.choose (-90, 90)), (1, pure Comes), (1, Folds <$> QuickCheck.choose (0, 11))])) \((left, top), deeds) ->
                let start = clicked left top (opened (page 12 []))
                    anchor = spots start
                    ends = [now | (deed, now) <- done (anchorRow (fst anchor)) start deeds, Drags _ _ <- [deed]]
                 in QuickCheck.conjoin [QuickCheck.counterexample (show (anchor, spots now)) (isAt (fst anchor) fst now || isAt (snd anchor) snd now) | now <- ends]
    , Tasty.localOption (Tasty.QuickCheck.QuickCheckTests 3000) $
        Tasty.QuickCheck.testProperty "with keys, the end that a motion doesn't move stays where it was" $
            QuickCheck.forAll ((,) <$> down <*> QuickCheck.listOf (QuickCheck.frequency [(8, Types <$> QuickCheck.elements ["h", "j", "k", "l", "w", "b", "e", "W", "0", "$", "3j", "2k", "G"]), (1, Wheels <$> QuickCheck.choose (-90, 90)), (1, pure Comes), (1, Folds <$> QuickCheck.choose (0, 11))])) \((left, top), deeds) ->
                let start = keys "d" (clicked left top (opened (page 12 [])))
                    anchor = spots start
                    states = done (anchorRow (fst anchor)) start deeds
                 in QuickCheck.conjoin [QuickCheck.counterexample (show (deed, spots before, spots now)) (or [one == other | let (from, to) = spots before; (from', to') = spots now, one <- [from, to], other <- [from', to']]) | (before, (deed@(Types _), now)) <- zip (start : map snd states) states]
    ]
  where
    Tools{..} = toolsOf fonts
    places = (,) <$> QuickCheck.choose (-20, 420) <*> QuickCheck.choose (-30, 10 * line + 30)
    down = (,) <$> QuickCheck.choose (100, 400) <*> QuickCheck.choose (0, 10 * line)
    isAt spot end now = spot == end (spots now)
    spots now = maybe (error "it is on nothing") (\cursor -> (cursor.from, cursor.to)) (cursorOf now) :: (Steps.Spot, Steps.Spot)
    anchorRow (Steps.Spot hops _) = [name | Right name <- hops]
    done anchored start = drop 1 . map (\(deed, _, now) -> (deed, now)) . scanl (\(_, (count, folded), now) deed -> step anchored deed count folded now) (Comes, (12, []), start)
    step anchored deed count folded now = case deed of
        Drags left top -> (deed, (count, folded), draggedTo left top now)
        Wheels by -> (deed, (count, folded), scrolledBy 200 50 by now)
        Types typed' -> (deed, (count, folded), keys typed' now)
        Comes -> (deed, (count + 1, folded), showing (page (count + 1) folded) now)
        Folds row
            | Text.show row `elem` anchored -> (deed, (count, folded), now)
            | otherwise -> let folded' = if row `elem` folded then filter (/= row) folded else row : folded in (deed, (count, folded'), showing (page count folded') now)
    page count folded = fixed (Log mempty mempty [Held (Just (Text.show row)) (logRow (Widget.Words "ann") (Just (Clock (TimeOfDay 9 (row `mod` 60) 0))) (if row `elem` folded then markdown "a line" else markdown (said row))) | row <- [0 .. count - 1 :: Int]])
    said row = case row `mod` 4 of
        0 -> "One paragraph that goes on for long enough to take several rows of the window that it is shown in"
        1 -> "Look:\n\n```\nlet one = two\n    three = four\n\nmain = one\n```\n\nThat's it."
        2 -> "- first\n- second and more\n\nand *then* a [link](https://example.com) at the end"
        _ -> "Short."

inText :: Fonts -> [Tasty.TestTree]
inText fonts =
    [ HUnit.testCase "motions select what they go by" $
        sequence_ [HUnit.assertEqual (show (text, from, typed')) expected (selected (keys typed' (at text from))) | (text, from, typed', expected) <- motions]
    , HUnit.testCase "what is cut and pasted" $
        sequence_
            [ HUnit.assertEqual typed' expected (after (keys typed' start))
            | (start, typed', expected) <-
                [ (hello, "x", (" world", (" ", 0)))
                , (hello, "xv", (" helloworld", ("hello", 1)))
                , (hello, "xV", ("hello world", ("hello", 0)))
                , (hello, "cv", ("hellohello world", ("hello", 5)))
                , (hello, "cV", ("hellohello world", ("hello", 0)))
                , (three, "X", ("two\nthree", ("t", 0)))
                , (three, "J", ("one two\nthree", (" ", 3)))
                , (three, "JJ", ("one two three", (" ", 7)))
                , (at "a\n   b\n\nc" (0, 1), "JJ", ("a b\nc", ("", 3)))
                , (hello, "x.", ("world", ("w", 0)))
                , (three, "Xv", ("two\none\nthree", ("one", 4)))
                , (three, "XV", ("one\ntwo\nthree", ("one", 0)))
                , (three, "Cv", ("one\none\ntwo\nthree", ("one", 4)))
                , (three, "jjX", ("one\ntwo", ("t", 4)))
                ]
            ]
    , HUnit.testCase "Delete is x" $
        after (fst (press (const Nothing) Press KDel [] hello)) @?= (" world", (" ", 0))
    , HUnit.testCase "where typing begins around a selection" $
        sequence_
            [ HUnit.assertEqual typed' (Just expected) (typedBefore (keys typed' (at text from)))
            | (text, from, typed', expected) <-
                [("quick", (0, 5), "i", ""), ("quick", (0, 5), "~i", "quic"), ("quick", (0, 5), "a", "quick"), ("quick", (0, 5), "~a", "q"), ("quick", (2, 2), "~i", "qu"), ("quick", (2, 2), "~a", "qu")]
            ]
    , HUnit.testCase "what was typed is left with its last character selected" $
        sequence_
            [ HUnit.assertEqual typed' expected (after (keys (typed' <> "!") start))
            | (start, typed', expected) <-
                [ (at "hello world" (0, 1), "iX", ("Xhello world", ("X", 0)))
                , (at "hello world" (0, 1), "aXY", ("hXYello world", ("Y", 2)))
                , (hello, "iX", ("Xhello world", ("X", 0)))
                , (hello, "aXY", ("helloXY world", ("Y", 6)))
                , (at "hello world" (0, 1), "oZ", ("hello world\nZ", ("Z", 12)))
                , (at "hello world" (0, 1), "sJ", ("Jello world", ("J", 0)))
                , (three, "jSX", ("one\nX\nthree", ("X", 4)))
                ]
            ]
    , HUnit.testCase "% goes to the bracket that matches" $
        sequence_
            [ HUnit.assertEqual (show (text, from)) expected (selected (keys typed' (at text from)))
            | (text, from, typed', expected) <-
                [("(qui(ck))", (3, 4), "%", ("(ck))", 4)), ("x(ab)c", (1, 2), "%", ("ab)", 2)), ("x(ab)c", (1, 2), "~%", ("(ab)", 1)), ("x(ab)c", (4, 5), "%", ("(ab)", 1)), ("a[b{c}d]e", (4, 5), "%", ("}", 5)), ("abc", (1, 2), "%", ("b", 1))]
            ]
    , HUnit.testCase "while typing, the arrows, Home and End move the place" $
        [ editedText (foldl' (\now key -> fst (press (const Nothing) Press key [] now)) three pressed)
        | pressed <- [[KChar 'i', KDown, KChar 'X'], [KChar 'A', KDown, KChar 'Y'], [KChar 'i', KDown, KDown, KEnd, KChar 'Z'], [KChar 'i', KDown, KHome, KUp, KChar 'W'], [KChar 'A', KDown, KDown, KHome, KChar 'V']]
        ]
            @?= map Just ["one\nXtwo\nthree", "one\ntwoY\nthree", "one\ntwo\nthreeZ", "Wone\ntwo\nthree", "one\ntwo\nVthree"]
    , HUnit.testCase "Escape and what only moves around the text aren't the command that . repeats" $
        map (fst . after . (`keys` hello)) ["x!.", "x^e."] @?= ["world", "world"]
    , HUnit.testCase "only letting go of d ends what holding it began" $ do
        let held = keys "d" (at "the quick brown fox" (4, 5))
            letGo key = fst . press (const Nothing) Release (KChar key) []
            repeated = fst (press (const Nothing) Repeat (KChar 'd') [] held)
            -- it goes on if the first character is still selected after another motion
            goesOn now = Text.isPrefixOf "q" (copied (keys "l" now))
        map goesOn [held, letGo 'd' (keys "l" held), letGo 'd' held, repeated, letGo 'x' (keys "l" held)] @?= [True, False, True, True, True]
    , HUnit.testCase "j goes by the rows of a wrapped line, and Enter as j does" $ do
        let long = into (rows [Text.unwords (replicate 60 "word")])
        copied (keys "~Wj~i" long) `seq` map (\now -> (typing now, copied (keys "d0d" now) /= copied (keys "d0d" long))) [keys "j" long] @?= [(False, True)]
        copied (fst (press (const Nothing) Press KEnter [] (into (rows ["```\na\nb\n```"])))) @?= "b"
    , HUnit.testCase "j and k keep the column" $ do
        let code = "data Timing = Timing\n    { refreshInterval :: NominalDiffTime\n    , restartBackoff :: NominalDiffTime\n    }\n\ndefaultTiming :: Timing"
        [(column, typed') | column <- [0 .. 19], let { start = at code (column, column + 1) }, (typed', expected) <- [("j", 21 + column), ("jk", column)], snd (selected (keys typed' start)) /= expected] @?= []
    , Tasty.QuickCheck.testProperty "j and k remember the column" $
        QuickCheck.forAll (QuickCheck.choose (0, 5)) \row -> QuickCheck.forAll (QuickCheck.choose (0, 36)) \wantedColumn -> QuickCheck.forAll (QuickCheck.listOf (QuickCheck.elements "jk")) \pressed -> QuickCheck.forAll (QuickCheck.elements [False, True]) \extending ->
            let lines' = ["data Timing = Timing", "    { refreshInterval :: NominalDiffTime", "    }", "", "defaultTiming :: Timing", "x"] :: [Text]
                sizes = map Text.length lines'
                starts = scanl (\place size -> place + size + 1) 0 sizes
                -- extending, one that turns back moves the other end
                moves = take 8 (if extending then filter (`elem` take 1 pressed) pressed else pressed)
                column = max 0 (min wantedColumn (sizes !! row - 1))
                start = starts !! row + column
                now = keys ((if extending then "d" else "") <> moves) (at (Text.intercalate "\n" lines') (start, min (start + 1) (starts !! row + sizes !! row)))
                row' = foldl' (\there move -> max 0 (min 5 (if move == 'j' then there + 1 else there - 1))) row moves
                (text, from) = selected now
             in if extending && take 1 moves == "j"
                    then from + Text.length text === starts !! row' + min (sizes !! row') (if sizes !! row == 0 then 0 else column + 1)
                    else from === starts !! row' + min (if extending then sizes !! row' else max 0 (sizes !! row' - 1)) column
    , HUnit.testCase "a motion with nowhere to go leaves a place between two characters" $
        map (copied . (`keys` keys "w" (into (rows ["one two", "three four"])))) ["w~w", "w~W", "wfz", "ww", "w~w~w"] @?= ["", "", "", "three ", ""]
    , HUnit.testCase "words are counted over lines and texts, up to the last" $ do
        map (selected . (`keys` at "one two\n  three\nfour" (0, 1))) ["2w", "3e", "9w"] @?= [("ne two\n  ", 1), ("ne two\n  three", 1), ("ne two\n  three\nfour", 1)]
        map (copied . (`keys` into (rows ["one two", "three four"]))) ["4w", "3e"] @?= ["three four", "three"]
    ]
  where
    Tools{..} = toolsOf fonts
    hello = at "hello world" (0, 5)
    three = at "one\ntwo\nthree" (0, 1)

overTexts :: Fonts -> [Tasty.TestTree]
overTexts fonts =
    [ HUnit.testCase "words go on into the next text and back" $
        map (copied . (`keys` into (rows ["one two", "three four"]))) ["ww", "www", "wwww", "wwwww", "wwwW", "wwwWW"] @?= ["two", "three ", "four", "four", "two", "one "]
    , HUnit.testCase "a selection goes over texts, and back a text at a time" $ do
        let texts' = into (writable ["one two three\nfour five", "alpha beta", "gamma delta"])
        map (copied . (`keys` texts')) ["djj", "djjj", "djjjk", "djjk", "djjkk", "djjl", "djj!", "djj!!"]
            @?= [ "one two three\nfour five\n\na"
                , "one two three\nfour five\n\nalpha beta\n\ng"
                , "one two three\nfour five\n\nalpha beta"
                , "one two three\nfour five"
                , "one two three\nfour five"
                , "one two three\nfour five\n\nal"
                , "one two three\nfour five\n\na"
                , "a"
                ]
        copied (keys "jjjdk" texts') @?= "alpha beta\n\ng"
        map (copied . (`keys` into (rows ["one two", "three four"]))) ["dwww", "dwwww", "dwwwwW", "dwwwwWWW"] @?= ["one two\n\n", "one two\n\nthree ", "one two\n\n", "one two"]
    , HUnit.testCase "after Escape a selection over texts is what is in the last one" $
        map (copied . (`keys` into (rows ["one two", "three four"]))) ["dj!l", "dj!k", "dj!,", "djl!e"] @?= ["h", "o", "t", "ree"]
    , HUnit.testCase "cutting takes what is of each text to edit, and the cursor is in the first" $ do
        let texts' = into (writable ["one two three\nfour five", "alpha beta", "gamma delta"])
            contents now = [fromMaybe "" (editedText (keys typed' (keys "gg" now))) | typed' <- ["", "j", "jj"]]
            cut = keys "djjx" texts'
        (copied cut, editedText cut, contents cut) @?= ("", Just "", ["", "lpha beta", "gamma delta"])
        editedText (keys "djjsX" texts') @?= Just "X"
        snd (press (const Nothing) Press (KChar 'x') [] (keys "djj" texts')) @?= Copied "one two three\nfour five\n\na"
        snd (press (const Nothing) Press (KChar 'x') [] (into (rows ["one"]))) @?= Unused
    , HUnit.testCase "all of a text is copied as it is written, and less as it is shown" $ do
        let marked = into (rows ["**bold** text and more", "next"])
        map (copied . (`keys` marked)) ["", "d$", "de", "dj"] @?= ["b", "**bold** text and more", "bold", "**bold** text and more\n\nn"]
        copied (keys "d$" (into (rows ["a\\_b"]))) @?= "a_b"
        copied (rows ["**bold** <@1>\n- item"]) @?= "**bold** <@1>\n- item"
    , HUnit.testCase "a list's marker isn't gone to, and is copied with what is of several items" $ do
        let list = into (rows ["- one two\n- three", "1. first"])
        map (copied . (`keys` list)) ["", "h", "w", "de", "j", "jh", "dj", "wdj", "jj", "jjh"] @?= ["o", "o", "ne ", "one", "t", "t", "• one two\n• t", "ne two\n• thre", "f", "f"]
    , HUnit.testCase "extending by rows takes the rest of the text before the next one" $ do
        let source = "first paragraph that goes on for a bit of text to wrap\n\nsecond paragraph\n\n- item one\n- item two\n\n```\ncode here\nmore code\n```\n\nlast"
            sizes = [Text.length (copied (keys ('d' : replicate count 'j') (into (rows [source, "next entry"])))) | count <- [0 .. 7]]
        HUnit.assertBool (show sizes) (and (zipWith (<) sizes (drop 1 sizes)))
        let paragraph = "The seventh barley jar I would leave closed for now it needs a tighter clay lid which is a longer errand"
            below = keys "jjjj" (into (rows [paragraph, "next entry"]))
        map (Text.isSuffixOf "\n\nn" . copied . (`keys` below)) ["kkdj", "kkdjj"] @?= [False, True]
    , Tasty.QuickCheck.testProperty "extending by rows always takes more, and leaves a text from its last row" $
        QuickCheck.forAll (QuickCheck.elements sources) \source -> QuickCheck.forAll (QuickCheck.choose (90, 700)) \width -> QuickCheck.forAll (QuickCheck.choose (6, 40)) \height -> QuickCheck.forAll (QuickCheck.listOf (QuickCheck.elements "wlhjk")) \approach ->
            let start = keys approach (into (sized width (height * line) (rowsShown [source, "next entry"])))
                states = take 60 (iterate (keys "j") (keys "d" start))
                extended = map copied states
                (within, beyond') = span (not . Text.isSuffixOf "\n\nn") extended
                grows = and (zipWith (\one other -> Text.length one < Text.length other || other == one && null beyond') within (drop 1 within))
             in QuickCheck.counterexample (show (Text.take 20 source, extended)) (Text.isInfixOf "next" (copied (keys "^j" start)) || grows)
    , HUnit.testCase "values are selected, copied and cut as text is" $ do
        let values' = writable ["**one**", "two", "three"]
            contents now = [fromMaybe "" (editedText (keys "^k" (keys typed' (keys "!!gg" now)))) | typed' <- ["", "j", "jj"]]
        map (copied . (`keys` values')) ["djj", "", "djjj", "dj!", "dj!!", "djdj", "djddj"] @?= ["**one**\n\ntwo\n\nthree", "**one**", "**one**\n\ntwo\n\nthree", "**one**\n\ntwo", "two", "three", "two\n\nthree"]
        (snd (press (const Nothing) Press (KChar 'x') [] (keys "djj" values')), contents (keys "djjx" values'), contents (keys "djx" values')) @?= (Copied "**one**\n\ntwo\n\nthree", ["", "", ""], ["", "", "three"])
        -- what is copied of values isn't lines
        editedText (keys "C^kv" values') @?= Just "***one***one**"
    , HUnit.testCase "a row's name, its time and its text are values in it alike, and letters are in each" $ do
        let row (name, minute, text) = thing (logRow (Widget.Words name) ((\at' -> Clock (TimeOfDay 9 at' 0)) <$> minute) (markdown text))
            log' = opened (fixed (map row [("ann", Just 4, "one two"), ("ninshubur", Just 5, "three"), ("", Nothing, "four"), ("cat", Just 6, "five")]))
            told typed' = copied (keys typed' log')
            answer typed' = snd (press (const Nothing) Press (KChar (last typed')) [] (keys (init typed') log'))
        -- beside a whole row there is nothing
        (map answer ["l", "h", "jl"], told "l" == told "") @?= ([Unused, Unused, Unused], True)
        -- its parts
        map told ["^k", "^kl", "^kll", "^klll", "^kllh", "^kj", "^klj", "^kllj"] @?= ["**ann**", "09:04", "one two", "one two", "09:04", "**ninshubur**", "09:05", "three"]
        map answer ["^kh", "^klll"] @?= [Unused, Unused]
        -- a row without a name and a time is come to as a whole, and left for what one came from
        map told ["^kljj", "^kljjj", "^kljjk", "^kl3j", "^kjj", "^kjjj", "^klljj", "^klljjj"] @?= ["four", "09:06", "09:05", "09:06", "four", "**cat**", "four", "five"]
        map told ["^kG", "^klG", "^klGgg", "^kllG"] @?= ["**cat**", "09:06", "09:04", "five"]
        -- the letters of each, from the one to the other
        map told ["^kll^k", "^kll^kh", "^kll^khhhhhh", "^kll^kj", "^kll^khj", "^kll^khjj", "^kll^khjjj", "^kll^khjjk", "^kll^khjj^kj", "^kll^kG", "^kll^kGgg"] @?= ["o", "4", "n", "t", "5", "four", "6", "5", "five", "f", "o"]
        -- in again to the column that it came out of
        map told ["^kll^j", "^kll^jj^k", "^kl^jj^k", "^kll^k^j^jj^k"] @?= [told "", "three", "09:05", "three"]
        -- a selection has what is between
        told "^kll^kdj" @?= "one two\n\n**ninshubur**\n09:05\nt"
    ]
  where
    Tools{..} = toolsOf fonts
    writable = opened . wholeOf . Texts
    prose = "one paragraph that goes on for long enough to take several rows of the window it is shown in" :: Text
    sources =
        [ Text.intercalate "\n\n" [prose, prose, prose]
        , Text.intercalate "\n\n" [prose, "- " <> prose <> "\n- second item\n- third item", prose]
        , Text.intercalate "\n\n" ["> " <> prose, "> second quote line", prose]
        , Text.intercalate "\n\n" [prose, "```\ncode here\n\nmore code\n```", prose]
        , Text.intercalate "\n\n" ["# heading", prose, "1. one\n2. two", prose]
        , "a\n\nb\n\nc\n\nd\n\ne"
        , "what i would change:\n- first thing to change\n- second thing to change\n- fourth"
        , "what i would change:\n\n1. first\n   - nested one\n   - nested two\n2. second\n\n> quoted\n> still quoted\n\nlast words"
        ]

amongRows :: Fonts -> [Tasty.TestTree]
amongRows fonts =
    [ Tasty.QuickCheck.testProperty "the cursor and its selection stay with a row that has a name, wherever it goes" \order inside ->
        let names = nub (map ((`mod` 6) . abs) order <> [2]) :: [Int]
            numbered numbers = fixed [Held (Just (Text.show number)) (markdown ("text of " <> Text.show number <> " with several words in it")) | number <- numbers]
            moved = keys (if inside then "^kwel" else "") (keys "jj" (opened (numbered [0 .. 3 :: Int])))
            later = showing (numbered names) moved
         in (copied later, copied (keys "dw" later), glasses later) === (copied moved, copied (keys "dw" moved), 1)
    , HUnit.testCase "a row with a name is the same one when it changes, and one that changes its name isn't" $ do
        let named names = fixed [Held (Just name) (markdown text) | (name, text) <- names]
            on = keys "j" (opened (named [("a", "one"), ("b", "two"), ("c", "three")]))
        map (copied . (`showing` on) . named) [[("b", "2"), ("a", "one")], [("a", "one"), ("d", "two"), ("c", "three")], [("a", "one"), ("c", "three")], [("a", "one")], [("b", "x"), ("b", "y")]] @?= ["2", "two", "three", "one", "x"]
    , HUnit.testCase "of a selection of rows of which one end goes, the other stays" $ do
        let on = keys "djj" (rows ["one", "two", "three", "four"])
        map (copied . (`showing` on) . messages) [["two", "three", "four"], ["one", "x", "three"]] @?= ["three", "one\n\nx\n\nthree"]
    , HUnit.testCase "a selection is kept within what a text has left" $ do
        let edited' text = fixed [Held (Just "a") (markdown text), Held (Just "b") (markdown "other")]
            on = keys "^kwde" (opened (edited' "one two three"))
        map (\text -> copied (showing (edited' text) on)) ["one two three", "one"] @?= ["ne two", "ne"]
        copied (showing (edited' "one two three") (showing (fixed [Held (Just "b") (markdown "other")]) on)) @?= "o"
    , HUnit.testCase "Ctrl+K goes back to where the cursor was in a value" $ do
        let texts' = rows ["one two three", "four five"]
        map (copied . (`keys` texts')) ["^kw^j^k", "^kww^jj^kw^jk^k", "^kwde^j^k"] @?= ["ne ", "two ", "ne two"]
        let group' = thing . map (thing . markdown)
        copied (keys "^kj^jj^jk^k" (opened (fixed [group' ["a", "b"], group' ["c", "d"]]))) @?= "b"
    , HUnit.testCase "going between values keeps the depth" $ do
        let leaf = thing . markdown
            group' = thing . map leaf
            nested = thing [leaf "a", group' ["b", "bb"]]
            down = opened (fixed [group' ["a", "b"], group' ["c", "d"]])
            ragged = opened (fixed [nested, leaf "e", group' ["c", "d"]])
            deeper = opened (fixed [nested, group' ["c", "d"]])
        [copied (keys typed' now) | (typed', now) <- [("^kjj", down), ("^kjjk", down), ("j", down), ("^kj", down), ("^kj^kjj", ragged), ("j^kk", deeper), ("^kj", ragged), ("j^kjj", down)]]
            @?= ["c", "b", "c\n\nd", "b", "e", "b\n\nbb", "b\n\nbb", "d"]
    , HUnit.testCase "the rows in sight stay where they are as the one at the top goes" $ do
        let on = scrolledBy 20 20 (5 * line) (rows (map Text.show [1 .. 40 :: Int]))
            without gone = showing (messages (map Text.show (filter (`notElem` gone) [1 .. 40 :: Int]))) on
        map (take 4 . shown) [on, without [6], without [2, 6, 7]] @?= [["6", "7", "8", "9"], ["5", "7", "8", "9"], ["4", "5", "8", "9"]]
    , HUnit.testCase "what comes between the cursor and the top scrolls, and leaves the cursor on its row" $ do
        let numbers from = map Text.show [from .. 40 :: Int]
            on = keys "9j" (rows (numbers 1))
            later = showing (messages (["1", "2"] <> map (<> "x") (numbers 3) <> numbers 3)) on
        (copied later, "10" `elem` shown later) @?= ("10", True)
        -- in a list that isn't a log, also as it outgrows the window
        let few = rows ["a", "b", "c"]
            more = showing (messages (["a", "b", "c"] <> numbers 1)) few
        (copied more, take 1 (shown more)) @?= ("a", ["a"])
    , HUnit.testCase "keys scroll by lines, half pages and pages, and leave the cursor in sight" $ do
        let many = into (rows (map Text.show [1 .. 200 :: Int]))
        [(take 1 (shown now), copied (keys "d$" now)) | typed' <- ["^e", "^e^y", "^d", "^d^u", "^f", "^f^b"], let { now = keys typed' many }] @?= [(["2"], "2"), (["1"], "2"), (["6"], "6"), (["1"], "6"), (["9"], "9"), (["1"], "9")]
        map (take 1 . shown . foldl' (\now key -> fst (press (const Nothing) Press key [] now)) many) [[KPageDown], [KPageDown, KPageUp]] @?= [["9"], ["1"]]
    , HUnit.testCase "scrolling pushes the cursor along in its column" $ do
        let tall = into (opened (wholeOf (Texts [Text.intercalate "\n" (replicate 100 "abcdef")])))
            on = keys "3l" tall
        map (copied . (`keys` on)) [concat (replicate 5 "^e"), concat (replicate 30 "^e"), concat (replicate 30 "^e") <> concat (replicate 25 "^y")] @?= ["d", "d", "d"]
        map glasses [keys (concat (replicate 30 "^e")) on, scrolledBy 20 20 (30 * line) on] @?= [1, 1]
    , HUnit.testCase "a value higher than the window is scrolled through before the cursor leaves it" $ do
        let numbered name = Text.intercalate "\n\n" [name <> Text.show number | number <- [1 .. 30 :: Int]]
            on = rows [numbered "a", numbered "b"]
            scrolledTo count = keys (concat (replicate count "^e")) on
        [(take 1 (shown now), Text.take 2 (copied now)) | now <- [scrolledTo 5, scrolledTo 25, scrolledTo 32]] @?= [(["a6"], "a1"), (["a26"], "a1"), (["b3"], "b1")]
        take 1 (shown (showing (messages [numbered "a", numbered "b", "c"]) (scrolledTo 5))) @?= ["a6"]
    , HUnit.testCase "a selection that is being extended stays as the page scrolls, and the next motion comes back to it" $ do
        let many = into (rows (map Text.show [1 .. 40 :: Int]))
            away = keys "dj^f^f" many
        (glasses away, copied (keys "" away), glasses (keys "j" away), copied (keys "j" away)) @?= (0, "1\n\n2", 1, "1\n\n2\n\n3")
    , HUnit.testCase "while typing, the page keys scroll away from the text, and what is typed comes back to it" $ do
        let page = wholeOf . Under "main"
            away = fst (press (const Nothing) Press KPageDown [] (keys "i" (into (opened (page 40)))))
        (typing away, "main" `elem` shown away, "main" `elem` shown (showing (page 41) away)) @?= (True, False, False)
        shown (typeIn "x" away) `shouldHave` "xmain"
    , HUnit.testCase "with nothing to be on, nothing is marked" $
        map glasses [opened (fixed ([] :: [Some])), showing (fixed ([] :: [Some])) (rows ["one"])] @?= [0, 0]
    ]
  where
    Tools{..} = toolsOf fonts
    shouldHave texts' text = HUnit.assertBool (show texts') (text `elem` texts')

-- | What a person does and sees.
data Tools = Tools
    { line :: Double
    , opened :: Whole -> Reading
    , messages :: [Text] -> Whole
    , rows, rowsShown :: [Text] -> Reading
    , into :: Reading -> Reading
    , keys :: String -> Reading -> Reading
    , at :: Text -> (Int, Int) -> Reading
    -- ^ In a text to edit, with what is between two places selected.
    , copied :: Reading -> Text
    , selected :: Reading -> (Text, Int)
    -- ^ What is selected, and from where on.
    , after :: Reading -> (Text, (Text, Int))
    , shown :: Reading -> [Text]
    , glasses :: Reading -> Int
    }

toolsOf :: Fonts -> Tools
toolsOf fonts = Tools{..}
  where
    line = lineHeight fonts (baseStyle 16)
    opened page = showing page (sized 408 (10 * line) (reading fonts 16))
    messages = fixed . map (thing . markdown)
    rows = opened . messages
    rowsShown = rows
    into = keys "^k"
    keys typed' now = case typed' of
        '~' : key : rest -> keys rest (pressed (KChar key) [MAlt] now)
        '^' : key : rest | key `elem` ("jkeyudfb" :: String) -> keys rest (pressed (KChar key) [MCtrl] now)
        '!' : rest -> keys rest (pressed KEsc [] now)
        key : rest -> keys rest (pressed (KChar key) [] now)
        [] -> now
    pressed key modifiers = fst . press (const Nothing) Press key modifiers
    at text (from, to) =
        let (before, across) = Text.breakOnEnd "\n" (Text.take from text)
            there = keys (replicate (Text.count "\n" before) 'j' <> "0") (into (opened (wholeOf (Texts [text]))))
            first = keys (replicate (Text.length across) 'l') there
         in if from == to && from < Text.length text && Text.index text from /= '\n' then keys "F\1" first else keys (if to > from + 1 then "d" <> replicate (to - from - 1) 'l' <> "d" else "") first
    copied now = case snd (press (const Nothing) Press (KChar 'c') [] now) of
        Copied text -> text
        other -> Text.show other
    selected now = (copied now, maybe (-1) Text.length (typedBefore (keys "i" now)))
    after now = (fromMaybe "nothing to edit" (editedText now), selected now)
    shown now = [Text.strip (foldMap (.text) runs) | pane <- Map.elems (scene now).panes, (_, Line{runs, place}) <- written pane, place.top > pane.frame.scrolled - 1]
    glasses now = length [() | pane <- Map.elems (scene now).panes, Glass places <- Map.elems pane.items, any (\place -> place.top + place.height > pane.frame.scrolled && place.top < pane.frame.scrolled + pane.frame.place.height) places]

motions :: [(Text, (Int, Int), String, (Text, Int))]
motions =
    [ (quick, (0, 1), "w", ("he ", 1))
    , (quick, (0, 1), "ww", ("quick ", 4))
    , (quick, (0, 1), "www", ("brown ", 10))
    , (quick, (0, 1), "wwww", ("fox", 16))
    , (quick, (0, 1), "wwwww", ("fox", 16))
    , (quick, (0, 1), "2w", ("he quick ", 1))
    , (quick, (4, 5), "w", ("uick ", 5))
    , (quick, (4, 9), "w", (" ", 9))
    , (quick, (4, 15), "w", (" ", 15))
    , (quick, (3, 4), "w", ("quick ", 4))
    , (quick, (4, 5), "W", ("the ", 0))
    , (quick, (8, 9), "W", ("quic", 4))
    , (quick, (4, 9), "W", ("the ", 0))
    , (quick, (0, 3), "W", ("the", 0))
    , (quick, (10, 11), "W", ("quick ", 4))
    , (quick, (4, 5), "0", ("the ", 0))
    , (quick, (0, 1), "0", ("t", 0))
    , (quick, (0, 1), "e", ("he", 1))
    , (quick, (4, 6), "e", ("ick", 6))
    , (quick, (4, 10), "w", ("brown ", 10))
    , (quick, (4, 5), "l", ("u", 5))
    , (quick, (4, 10), "~w", ("", 10))
    , (quick, (16, 19), "~w", ("", 19))
    , (quick, (0, 4), "~W", ("", 0))
    , (quick, (0, 1), "fz", ("", 1))
    , (quick, (3, 4), "Fz", ("", 3))
    , (quick, (4, 6), "tk", ("ic", 6))
    , (quick, (4, 6), "tktk", ("", 8))
    , (quick, (4, 10), "e", ("brown", 10))
    , (quick, (5, 6), "w", ("ick ", 6))
    , (quick, (5, 6), "wW", ("qu", 4))
    , (quick, (4, 5), "Ww", ("quick ", 4))
    , (quick, (5, 6), "W", ("q", 4))
    , (quick, (0, 1), "ee", (" quick", 3))
    , (quick, (4, 5), "e", ("uick", 5))
    , (quick, (4, 9), "e", (" brown", 9))
    , (quick, (10, 11), "E", (" ", 9))
    , (quick, (4, 5), "E", (" ", 3))
    , (quick, (0, 1), "E", ("t", 0))
    , (quick, (4, 9), "~e", ("", 9))
    , (quick, (4, 5), "~E", (" q", 3))
    , (quick, (4, 5), "l", ("u", 5))
    , (quick, (4, 5), "h", (" ", 3))
    , (quick, (0, 1), "h", ("t", 0))
    , (quick, (18, 19), "l", ("x", 18))
    , (quick, (0, 1), "2l", ("he", 1))
    , (quick, (0, 1), "fq", ("he q", 1))
    , (quick, (0, 1), "tq", ("he ", 1))
    , (quick, (0, 1), "fx", ("he quick brown fox", 1))
    , (quick, (3, 4), "tq", ("", 4))
    , (quick, (16, 17), "Fe", ("e quick brown ", 2))
    , (quick, (16, 17), "Te", (" quick brown ", 3))
    , (lines3, (10, 11), "w", ("rown\n", 11))
    , (lines3, (12, 13), "l", ("w", 13))
    , (lines3, (14, 15), "l", ("n", 14))
    , (lines3, (4, 5), "$", ("uick brown", 5))
    , (lines3, (20, 21), "^", ("fox ", 16))
    , (lines3, (20, 21), "0", ("fox ", 16))
    , (lines3, (4, 5), "j", ("j", 20))
    , (lines3, (4, 9), "j", ("s", 24))
    , (lines3, (4, 10), "j", (" ", 25))
    , (lines3, (20, 21), "k", ("q", 4))
    , (lines3, (20, 21), "j", ("", 31))
    , (lines3, (20, 21), "jj", ("t", 35))
    , (quick, (4, 9), "~l", ("q", 4))
    , (quick, (4, 9), "~h", ("k", 8))
    , (quick, (4, 5), "~w", ("quick ", 4))
    , (quick, (4, 9), "~w", ("quick ", 4))
    , (quick, (4, 19), "~w", ("quick ", 4))
    , (quick, (8, 9), "~W", ("quick", 4))
    , (quick, (4, 9), "~W", ("", 4))
    , (quick, (4, 9), "~fo", ("quick bro", 4))
    , (quick, (4, 19), "~Fo", ("ox", 17))
    , (lines3, (4, 9), "~j", ("j", 20))
    , (lines3, (20, 25), "~k", ("k", 8))
    , ("a-b-c-d", (0, 1), "f-", ("-", 1))
    , ("a-b-c-d", (0, 1), "f-;", ("b-", 2))
    , ("a-b-c-d", (0, 1), "f-;:", ("-", 1))
    , ("a-b-c-d", (0, 1), "f-;;", ("c-", 4))
    , ("a-b-c-d", (6, 7), "F-;", ("-c", 3))
    , ("a-b-c-d", (0, 1), "f-~;", ("", 2))
    , ("a-b-c-d", (0, 1), "f-;~:", ("-", 3))
    , (quick, (0, 1), "w.", ("quick ", 4))
    , (quick, (0, 1), "2w.", ("brown fox", 10))
    , (quick, (0, 1), "w.;", ("quick ", 4))
    , (quick, (4, 9), ",", ("k", 8))
    , (quick, (4, 9), "~,", ("q", 4))
    , (quick, (4, 5), ",", ("q", 4))
    , (quick, (4, 9), "dl", ("quick ", 4))
    , (quick, (4, 9), "dh", (" quick", 3))
    , (quick, (4, 9), "d~h", ("quic", 4))
    , (quick, (4, 9), "d~l", ("uick", 5))
    , (quick, (4, 5), "dw", ("quick ", 4))
    , (quick, (4, 9), "dw", ("quick ", 4))
    , (quick, (4, 9), "dww", ("quick brown ", 4))
    , (quick, (4, 19), "d~w", ("brown fox", 10))
    , (quick, (4, 9), "d~w", (" ", 9))
    , (quick, (8, 9), "dW", ("quick", 4))
    , (quick, (4, 9), "dW", ("the quick", 0))
    , (quick, (4, 9), "dfo", ("quick bro", 4))
    , (quick, (4, 9), "dto", ("quick br", 4))
    , (quick, (4, 19), "d~fo", ("wn fox", 13))
    , (quick, (4, 19), "d~Fo", ("quick brown f", 4))
    , (quick, (8, 15), "dFe", ("e quick brown", 2))
    , (lines3, (4, 9), "dj", ("quick brown\nfox jumps", 4))
    , (lines3, (20, 25), "dk", ("quick brown\nfox jumps", 4))
    ]
  where
    quick = "the quick brown fox"
    lines3 = "the quick brown\nfox jumps over\n\nlast"
