-- | Tests of pages taking each other's place.
module TurnSpec (tests) where

import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Hekhal.Internal.Ink qualified as Ink
import Hekhal.Internal.Moving (Moving (ink))
import Hekhal.Internal.Moving qualified as Moving
import Hekhal.Internal.Native (Leaf (..), Plane (..), Strip (..))
import Hekhal.Internal.Turn
import Hekhal.Scene (Face (..), Frame (..), Ink (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), Style (..), Weight (..))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Turn"
        [ HUnit.testCase "what is entered comes from the right, and what it is from goes out to the left" $ do
            let turning = aimed inner (scene "inner") (aimed outer (scene "outer") none)
            lefts turning "inner" @?= [("outer", 0), ("inner", 100), ("chip", 5)]
            HUnit.assertBool "both are on their way" (all (\(_, left) -> left > -100 && left < 100) (lefts (advanced 0.05 turning) "inner"))
            lefts (advanced 2 turning) "inner" @?= [("inner", 0), ("chip", 5)]
            resting (advanced 2 turning) @?= True
        , HUnit.testCase "going back they go the other way, also from halfway" $ do
            let entered = aimed inner (scene "inner") (aimed outer (scene "outer") none)
                halfway = advanced 0.05 entered
            lefts (aimed outer (scene "outer") (advanced 2 entered)) "outer" @?= [("inner", 0), ("outer", -100), ("chip", 5)]
            Map.fromList (map rounded (lefts (aimed outer (scene "outer") halfway) "outer")) @?= Map.fromList (map rounded (lefts halfway "inner"))
        , HUnit.testCase "what both have at the top stays where it is, and what comes after that goes" $ do
            let turning = advanced 0.05 (aimed inner (said ["one", "two", "three"]) (aimed outer (said ["one", "two", "four", "five"]) none))
                there = [(run.text, run.left + pane'.frame.place.left == 0) | pane' <- Map.elems (seen turning (said ["one", "two", "three"])).panes, Line{runs} <- Map.elems pane'.items, run <- runs]
            sort there @?= [("five", False), ("four", False), ("one", True), ("three", False), ("two", True)]
        , HUnit.testCase "to a branch that stands beside, only what both share goes over to it" $ do
            let turning = aimed (lane 2 "fork" [("main", 0, 20, [4]), ("fork", 100, 0, [1])]) (lanes' ["four"] 100 ["one", "two", "three"]) (aimed (lane 1 "main" [("main", 0, 0, [1]), ("fork", 100, 20, [4])]) (lanes' ["three"] 0 ["one", "two", "four"]) none)
                places now = placesIn (seen now (lanes' ["four"] 100 ["one", "two", "three"]))
            places turning @?= [("four", 0), ("one", 0), ("three", 100), ("two", 0)]
            HUnit.assertBool "it isn't on its way" (all (\left -> left > 0 && left < 100) [left | (text, left) <- places (advanced 0.05 turning), text `elem` ["one", "two"]])
            [left | (text, left) <- places (advanced 0.05 turning), text `elem` ["three", "four"]] @?= [0, 100]
            places (advanced 2 turning) @?= [("four", 0), ("one", 100), ("three", 100), ("two", 100)]
        , HUnit.testCase "in a window without room for both, what they share stays, and the branches go by" $ do
            let turning = aimed (lane 2 "fork" [("main", -100, 20, []), ("fork", 0, 0, [1])]) (said ["one", "two", "three"]) (aimed (lane 1 "main" [("main", 0, 0, [1]), ("fork", 100, 20, [])]) (said ["one", "two", "four"]) none)
                places now = placesIn (seen now (said ["one", "two", "three"]))
            places turning @?= [("four", 0), ("one", 0), ("three", 100), ("two", 0)]
            HUnit.assertBool "they aren't on their way" (and [if text == "four" then left < 0 && left > -100 else left > 0 && left < 100 | (text, left) <- places (advanced 0.05 turning), text `elem` ["three", "four"]])
            places (advanced 2 turning) @?= [("one", 0), ("three", 0), ("two", 0)]
        , HUnit.testCase "what a page is loaded with while it comes in is print, and what it says after that is ink" $ do
            let loading = Moving.aimed 1 Nothing (Leaf 2 (Map.singleton 1 0) False alone) (said ["row"])
                loaded = Moving.aimed 1 Nothing (Leaf 2 (Map.singleton 1 1) True alone) (said ["row", "one"])
                more = Moving.aimed 1 Nothing (Leaf 2 (Map.singleton 1 2) True alone) (said ["row", "one", "two"])
                from = Moving.aimed 1 Nothing (Leaf 1 (Map.singleton 1 0) True alone) (said ["row", "other"]) Moving.still
                isPrint now = Ink.resting now.ink
            map isPrint [loaded (loading from), more (loaded (loading from)), loaded (loading Moving.still)] @?= [True, False, False]
        ]
  where
    lane number branch strips = Leaf number Map.empty True Plane{branch, strips = Map.fromList [(called, Strip{left, foot, panes = Set.fromList panes}) | (called, left, foot, panes) <- strips]}
    -- what a branch beside has after the first two lines, and the page
    lanes' others left texts = Scene{caret = Nothing, panes = Map.fromList [(1, column left 0 texts), (4, column (100 - left) 20 others)]}
    column left top texts = pane "page" left 100 [Line{place = Rectangle 0 (top + 10 * number) 100 10, baseline = top + 10 * number + 8, markers = 0, runs = [Run 0 prose text Nothing]} | (number, text) <- zip [0 ..] texts]
    placesIn now = sort [(text, round (run.left + pane'.frame.place.left) :: Int) | pane' <- Map.elems now.panes, Line{runs} <- Map.elems pane'.items, run@Run{text} <- runs]
    outer = Leaf 1 Map.empty True alone
    inner = Leaf 2 Map.empty True alone
    alone = Plane "" Map.empty
    scene name = Scene{panes = Map.fromList [(1, pane name 0 100 []), (1000, pane "chip" 5 10 [Floating (Rectangle 0 0 10 10) Nothing])], caret = Nothing}
    pane name left width items = Pane{frame = Frame{name, place = Rectangle left 0 width 50, scrolled = 0}, items = Map.fromList (zip [0 ..] items)}
    said texts = Scene{panes = Map.fromList [(1, pane "page" 0 100 [Line{place = Rectangle 0 (10 * number) 100 10, baseline = 10 * number + 8, markers = 0, runs = [Run 0 prose text Nothing]} | (number, text) <- zip [0 ..] texts])], caret = Nothing}
    prose = Style{face = Prose, size = 15, weight = Regular, italic = False, underline = False, struck = False, wet = False, ink = Foreground, ground = Nothing}
    lefts turn name = [(shown.frame.name, shown.frame.place.left) | shown <- Map.elems (seen turn (scene name)).panes]
    rounded (name, left) = (name, round (left * 1000) :: Int)
