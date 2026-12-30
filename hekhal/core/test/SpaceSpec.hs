-- | Tests of what is in sight of a view as it changes and scrolls.
module SpaceSpec (tests) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Hekhal.Internal.Body (Widget (body))
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Layout.Document (baseStyle, columnGap, lineHeight)
import Hekhal.Internal.Layout.Node (Area (..))
import Hekhal.Internal.Layout.Space
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Shape (Fonts)
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), written)
import Hekhal.Widget (Column (..), Editable (..), Flow (..), List (..), Row (..), Share (..), Some (..), Words (..), markdown)
import Pages qualified
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | A row of a log, which must not be asked what it shows past the first hundred.
newtype Numbered = Numbered Int
    deriving (Eq)

instance Widget Numbered where
    shown (Numbered number)
        | number >= 100 = error "what is out of sight was laid out"
        | otherwise = markdown (Text.show number)

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Space"
        [ HUnit.testCase "only what is in sight is laid out" $
            shown (showing (body (map Numbered [0 .. 9999])) empty) @?= map Text.show [0 .. 9 :: Int]
        , HUnit.testCase "what is at its end stays there as it grows, and what isn't stays where it is" $ do
            let short = showing (rows [1 .. 3]) empty
                long = showing (rows [1 .. 30]) short
                up = scrolledBy [] (-3 * line) long
                longer = showing (rows [1 .. 40]) up
            map shown [long, up, longer, scrolledBy [] 1000 longer] @?= map (map Text.show) [[21 .. 30], [18 .. 27], [18 .. 27], [31 .. 40 :: Int]]
        , HUnit.testCase "a log that doesn't fill the window is at its bottom" $ do
            let bottoms now = [round ((above + place.top + place.height) / line) | pane <- Map.elems (drawn now).panes, let above = pane.frame.place.top - pane.frame.scrolled, (_, Line{place}) <- written pane] :: [Int]
                short = showing (entries [1 .. 3]) empty
            map bottoms [short, scrolledToEnd [] short, scrolledBy [] (-line) short, showing (entries [1 .. 4]) short, showing (entries [1, 2]) short] @?= [[8, 9, 10], [8, 9, 10], [8, 9, 10], [7 .. 10], [9, 10]]
            shown (showing (entries [1 .. 30]) short) @?= map Text.show [21 .. 30 :: Int]
        , HUnit.testCase "a long view begins at its start" $
            shown (showing (rows [1 .. 30]) empty) @?= map Text.show [1 .. 10 :: Int]
        , HUnit.testCase "what comes and goes above moves nothing" $ do
            let before = scrolledBy [] (5 * line) (showing (rows [1 .. 30]) empty)
                after = showing (rows ([-5 .. 0] <> [3 .. 30])) before
            shown after @?= shown before
            Map.map ((.items) . onlyPane) (Map.singleton () after) @?= Map.map ((.items) . onlyPane) (Map.singleton () before)
        , HUnit.testCase "a row that changes keeps its place, and is all that is sent" $ do
            let before = showing (rows [1 .. 30]) empty
                after = showing (rows ([1 .. 4] <> [500] <> [6 .. 30])) before
                differing = Map.differenceWith (\one other -> if one == other then Nothing else Just one) (onlyPane after).items (onlyPane before).items
            [foldMap (.text) runs | Line{runs} <- Map.elems differing] @?= ["500\n"]
        , HUnit.testCase "scrolling sends what comes into sight" $ do
            let before = showing (rows [1 .. 30]) empty
                after = scrolledBy [] line before
            Map.keys (Map.difference (onlyPane after).items (onlyPane before).items) @?= [10]
            Map.isSubmapOf (Map.delete 10 (onlyPane after).items) (onlyPane before).items @?= True
        , HUnit.testCase "views side by side share the space, and each scrolls by itself" $ do
            let both = showing (body (Row [List (numbered [1 .. 30]), List (numbered [101 .. 130])])) empty
                scrolled = scrolledBy [1] (2 * line) both
            map (\pane -> (hundredths pane.frame.place.left, texts pane)) (Map.elems (drawn scrolled).panes) @?= [(0, map Text.show [1 .. 10 :: Int]), (hundredths (fromIntegral (floor ((400 - columnGap 16) / 2) :: Int) + columnGap 16), map Text.show [103 .. 112 :: Int])]
        , HUnit.testCase "what there is to write on at the end of a log stays, and the log goes under its edge" $ do
            let page count draft = showing (body (Log mempty mempty (numbered [1 .. count], Editable (Place.place draft))))
                end = page 60 "one" (sized 400 (30 * line) (space fonts 16))
                up by = scrolledBy [] (-by) end
                heights now = [(hundredths pane.frame.place.top, hundredths pane.frame.place.height) | pane <- Map.elems (drawn now).panes]
                shadow now = [hundredths strength | pane <- Map.elems (drawn now).panes, Shadow _ strength <- Map.elems pane.items]
                log' = texts . onlyPane
                sheet now = texts ((drawn now).panes Map.! 2)
                edge = 28 * line - 3
            map heights [end, up line] @?= replicate 2 [(0, hundredths edge), (hundredths (29 * line - 6), hundredths (line + 6))]
            map shadow [end, up (line / 2), up line, up 100, page 3 "one" end] @?= [[0], [0.5], [1], [1], [0]]
            map (take 1 . reverse . log') [end, up 100, page 61 "one" end] @?= [["60"], ["55"], ["61"]]
            -- nothing that comes moves what is read, unless that is the end
            map (take 3 . log') [page 61 "one" (up 100), page 60 "one\ntwo\nthree" (up 100)] @?= replicate 2 (take 3 (log' (up 100)))
            map (take 1 . reverse . log') [page 60 "one\ntwo\nthree" end] @?= [["60"]]
            map sheet [end, up 100, page 60 "one\ntwo" (up 100)] @?= [["one"], ["one"], ["one", "two"]]
        , HUnit.testCase "a short sheet is up to half as high as the window, and what is written on it is scrolled in its dent" $ do
            let lines' = Text.intercalate "\n" (map Text.show [1 .. 40 :: Int])
                now = showing (body (Log mempty mempty (numbered [1 .. 60], Editable (Place.place lines')))) (sized 400 (30 * line) (space fonts 16))
                down = foldl' (\there (area, _) -> maybe there (const (scrolledToEnd area.path there)) area.edge) now now.areas
                slots there = take 1 [(hundredths (inside.top - pane.frame.scrolled), hundredths inside.height) | Just pane <- [Map.lookup 2 (drawn there).panes], Slot inside <- Map.elems pane.items]
                sheet there = texts ((drawn there).panes Map.! 2)
            map slots [now, down] @?= replicate 2 [(0, 15 * line)]
            (take 1 (sheet now), take 1 (reverse (sheet down))) @?= (["1"], ["40"])
        , HUnit.testCase "what is side by side has its first lines on one baseline" $ do
            let baselines page = [pane.frame.place.top + baseline | pane <- Map.elems (drawn (showing page empty)).panes, (_, Line{baseline}) <- written pane]
                cells = map markdown ["name", "```\ncode\n```"]
                code = baselines (body (drop 1 cells))
                prose = baselines (rows [1])
            baselines (body [Row cells]) @?= replicate 2 (maximum (code <> prose))
        , HUnit.testCase "a column divides its height, and each part scrolls by itself" $ do
            let both = showing (body (Column (Share 1 (numbered [1 .. 30]), Share 4 (numbered [101 .. 130])))) empty
            map (\pane -> (hundredths pane.frame.place.top, texts pane)) (Map.elems (drawn (scrolledBy [1] line both)).panes) @?= [(0, map Text.show [1, 2 :: Int]), (hundredths (2 * line), map Text.show [102 .. 109 :: Int])]
        , HUnit.testCase "words and things run on as a paragraph, around what is neither" $ do
            let flow = Flow [Some (Words "one two"), Some (Pages.thing (Words "[x]")), Some (Words ""), Some (Words "three"), Some (numbered [1]), Some (Words "four")]
            shown (showing (body [flow]) empty) @?= ["one two  [x]  three", "1", "four"]
        ]
  where
    line = lineHeight fonts (baseStyle 16)
    hundredths number = fromIntegral (round (100 * number) :: Int) / 100 :: Double
    empty = window 400
    -- one with so much width for its lines, and ten of them
    window width = sized (width + 2 * overhang) (10 * line) (space fonts 16)
    numbered = map (markdown . Text.show) :: [Int] -> [Some]
    rows = body . numbered
    entries = body . Log mempty mempty . numbered
    texts pane = [Text.strip (foldMap (.text) runs) | (_, Line{runs}) <- written pane]
    drawn = scene (const itemsIn) Nothing
    onlyPane now = (Map.!) (drawn now).panes 1
    shown now = [text | pane <- Map.elems (drawn now).panes, text <- texts pane]
