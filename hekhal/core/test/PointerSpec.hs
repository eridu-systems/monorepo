-- | Tests of the mouse's cursor.
module PointerSpec (tests) where

import Data.Map.Strict qualified as Map
import Hekhal.Internal.Layout.Document (baseStyle)
import Hekhal.Internal.Liquid (Part (..), around, filled, tense)
import Hekhal.Internal.Pointer
import Hekhal.Scene (Frame (..), Item (..), Lead (To), Pane (..), Rectangle (..), Run (..), Scene (..))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Pointer"
        [ HUnit.testCase "its tip is where the mouse is, and it is drawn out along its way, and bent along a circle" $ do
            let there = pointedAt empty Loose (100, 50) Nothing
                gone = pointedAt empty Loose (200, 150) (Just there)
                placeOf at = around (map (.place) (shape at))
                there' = pointedAt empty Loose (200, 150) Nothing
            HUnit.assertBool (show (placeOf gone)) (abs ((placeOf gone).left - 200) < 1 && abs ((placeOf gone).top - 150) < 1 && (placeOf gone).height > (placeOf there').height * 1.1)
            let circling = foldl' (\it step -> pointedAt empty Loose (200 + 60 * cos (step / 6), 200 + 60 * sin (step / 6)) (Just (advanced (1 / 60) it))) (pointedAt empty Loose (260, 200) Nothing) [1 .. 60]
                -- how much of it is outside a circle through its tip and inside of one that is as wide as it is
                far = [sqrt ((x - 200) ^ (2 :: Int) + (y - 200) ^ (2 :: Int)) | part <- shape circling, let x = part.place.left; y = part.place.top + part.place.height / 2]
            HUnit.assertBool (show (minimum far, maximum far)) (maximum far - minimum far < 25)
            (resting there, resting gone, map (.place) (shape (advanced 1 gone)) == map (.place) (shape there')) @?= (True, False, True)
        , HUnit.testCase "it is an arrow, and over text a line as high as it is" $ do
            let extent at = let place = around (map (.place) (shape at)) in (place.width > 8, place.height)
                onText = pointedAt text Loose (50, 30) (Just (pointedAt text Loose (50, 200) Nothing))
            fst (extent onText) @?= True
            let (wide, high) = extent (iterate (advanced 0.1) onText !! 20)
            (wide, abs (high - snd (extent (pointedAt empty Loose (50, 200) Nothing))) < 1) @?= (False, True)
        , HUnit.testCase "over a link it fills its dent, with a bead where the mouse is, but not while it chooses" $ do
            let settledAt grip x = iterate (advanced 0.1) (pointedAt text grip (x, 30) (Just (pointedAt text Loose (50, 200) Nothing))) !! 20
                extent at = let place = around (map (.place) (shape at)) in (round place.left, round place.width) :: (Int, Int)
            (linkAt text 50 30, linkAt text 100 30) @?= (Nothing, Just (To "test:there"))
            (extent (settledAt Loose 100), extent (settledAt Loose 90)) @?= ((77, 49), (77, 49))
            (map (.place) (bead 2 (settledAt Loose 100)) == map (.place) (bead 2 (settledAt Loose 90)), snd (extent (settledAt Held 100)) < 8, bead 2 (settledAt Held 100)) @?= (False, True, [])
        , HUnit.testCase "in glass it is a part of that, draws it out as it leaves, and then comes off" $ do
            let row = Scene (Map.singleton 0 (Pane (Frame "" (Rectangle 0 0 400 400) 0) (Map.singleton 0 (Glass [Rectangle 20 20 100 20])))) Nothing
                glass = tense 1 [Rectangle 20 20 100 20]
                later seconds at = iterate (advanced (seconds / 10)) at !! 10
                inside = later 2 (pointedAt row Loose (100, 30) Nothing)
                left = pointedAt row Loose (134, 30) (Just inside)
                between at = maybe 0 (filled 127 30) (joined at glass) > 0.5
            (null (bead 2 inside), maximum (0 : map (.place.width) (shape inside)) < 1, fmap length (joined inside glass) == Just (length glass + 1)) @?= (False, True, True)
            (between left, between (later 1 left), null (bead 2 (later 1 left))) @?= (True, False, True)
        , HUnit.testCase "moved to and fro it changes its form no faster than it moves, and glass joins whatever of it is on that" $ do
            let xs = [200 + 80 * sin (step / 5) | step <- [0 .. 120]]
                -- it is seldom quite level
                forms = [around (map (.place) (shape it)) | it <- scanl (\it (x, wobble) -> pointedAt empty Loose (x, 200 + wobble) (Just (advanced (1 / 60) it))) (pointedAt empty Loose (200, 200) Nothing) (zip xs (cycle [0, 1, 1, 0, 1, 0, 0]))]
                changes = zipWith (\one other -> max (abs (one.width - other.width)) (abs (one.height - other.height))) forms (drop 1 forms)
                glass = tense 1 [Rectangle 20 20 100 20]
            HUnit.assertBool (show (maximum changes)) (maximum changes < 6)
            fmap length (joined (pointedAt empty Loose (100, 2) Nothing) glass) == Nothing @?= False
        , HUnit.testCase "what is near is drawn to it, and what is far is as it was" $ do
            let glass = tense 1 [Rectangle 0 0 100 40]
                pulled x = drawnTo (pointedAt empty Loose (x, 20) Nothing) glass
            pulled 200 @?= glass
            -- how far the shape reaches at the pointer's height
            let reach x = length (takeWhile (\at -> filled at 20 (pulled x) > 0.5) [60, 60.25 ..]) :: Int
            HUnit.assertBool (show (map reach [200, 118])) (reach 118 > reach 200)
        ]
  where
    empty = Scene Map.empty Nothing
    text = Scene (Map.singleton 0 (Pane (Frame "" (Rectangle 0 0 400 400) 0) (Map.singleton 0 (Line (Rectangle 20 20 100 20) 15 0 [Run 20 (baseStyle 15) "words " Nothing, Run 80 (baseStyle 15) "link" (Just (To "test:there"))])))) Nothing
