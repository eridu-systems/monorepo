-- | Tests of how windows of mercury come and go.
module MercurySpec (tests) where

import Data.Map.Strict qualified as Map
import Hekhal.Internal.Liquid (Part (..), filled)
import Hekhal.Internal.Mercury hiding (aimed)
import Hekhal.Internal.Mercury qualified as Mercury
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Scene (..))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Mercury"
        [ HUnit.testCase "a window comes out of what opened it, on a neck that breaks" $ do
            let after seconds = advanced seconds (aimed opened none)
                apart now = [length layer.shapes | layer <- snd (layers opened now)]
            placeOf (after 0) 2 @?= Just (Rectangle 26 19 24 0)
            HUnit.assertBool "it shrinks on the way" (let heights = [fmap (.height) (placeOf (after (number / 140)) 2) | number <- [0 .. 9]] in and (zipWith (<) heights (drop 1 heights)))
            map (apart . after) [0, 0.02] @?= [[1], [1]]
            (resting (advanced 3 (after 1)), placeOf (after 1) 2, apart (after 1)) @?= (True, Just window, [2])
        , HUnit.testCase "it goes back in when it closes" $ do
            let after seconds = advanced seconds (aimed closed (advanced 1 (aimed opened none)))
                parts now = sum [length shape | layer <- snd (layers closed now), shape <- layer.shapes]
            HUnit.assertBool "it is gone at once" (parts (after 0.05) > parts (after 1))
            HUnit.assertBool "it doesn't shrink" (fmap (.height) (placeOf (after 0.1) 2) < Just 100)
            placeOf (after 1) 2 @?= Nothing
        , HUnit.testCase "it stays joined to the chip that it hangs under, and to the row that it stands beside" $ do
            let between x y from place now = maximum [filled x y shape | layer <- snd (layers (Scene (Map.fromList [(1, floating from Nothing), (2, floating place (Just (Rectangle (from.left - place.left) (from.top - place.top) from.width from.height)))]) Nothing) now), shape <- layer.shapes]
                opening from place = [between x y from place now | now <- take 100 (iterate (advanced 0.02) (aimed (Scene (Map.fromList [(2, floating place (Just (Rectangle (from.left - place.left) (from.top - place.top) from.width from.height)))]) Nothing) none))]
                  where
                    (x, y) = if place.top > from.top + from.height then (38, from.top + from.height + 3.5) else (from.left + from.width + 3.5, from.top + 9)
                below = opening chip (Rectangle 8 33 130 160)
                beside = opening chip (Rectangle 75 8 130 160)
            HUnit.assertBool (show below) (last below > 0.5)
            HUnit.assertBool (show beside) (last beside > 0.5)
        , HUnit.testCase "the neck of a short window doesn't show over its top" $ do
            let left = Rectangle 8 33 66 50
                right = Rectangle 81 33 66 50
                row = Rectangle 14 39 54 18
                short = Scene (Map.fromList [(1, floating left Nothing), (2, floating right (Just (Rectangle (row.left - right.left) (row.top - right.top) row.width row.height)))]) Nothing
                rest = advanced 3 (advanced 1 (aimed short none))
                over = [filled x 31.5 shape | layer <- snd (layers short rest), shape <- layer.shapes, x <- [50 .. 105]]
            HUnit.assertBool (show (maximum over)) (maximum over < 0.5)
        , HUnit.testCase "it leans the way it went for half a second or so" $ do
            let after seconds = advanced seconds (aimed opened none)
                flowing = foldl' (\now _ -> advanced 0.01 now) (after 0) [1 .. 30 :: Int]
                lowest :: Windows -> Double
                lowest now = maximum [part.place.top + part.place.height | layer <- snd (layers opened now), shape <- layer.shapes, part <- shape]
                later = foldl' (\now _ -> advanced 0.02 now) flowing [1 .. 150 :: Int]
            HUnit.assertBool (show (lowest flowing)) (lowest flowing > 222.5 && lowest flowing < 226)
            (resting flowing, resting later) @?= (False, True)
            lowest later @?= 222
        , HUnit.testCase "what is over something else that floats is above it, and the rest is one layer" $ do
            let over scene = [map fst layer.panes | layer <- snd (layers scene none)]
            over (Scene (Map.fromList [(1, floating chip Nothing), (2, floating window Nothing), (3, Pane (Frame "text" window 0) Map.empty)]) Nothing) @?= [[1, 2, 3]]
            over (Scene (Map.fromList [(1, floating window Nothing), (2, floating (Rectangle 50 80 200 100) Nothing)]) Nothing) @?= [[1], [2]]
        ]
  where
    chip = Rectangle 8 8 60 18
    window = Rectangle 8 62 130 160
    closed = Scene (Map.singleton 1 (floating chip Nothing)) Nothing
    opened = Scene (Map.fromList [(1, floating chip Nothing), (2, floating window (Just (Rectangle 0 (-54) 60 18)))]) Nothing
    floating place@(Rectangle _ _ width height) from = Pane (Frame "floating" place 0) (Map.singleton 0 (Floating (Rectangle 0 0 width height) from))

aimed :: Scene -> Windows -> Windows
aimed = Mercury.aimed (const False)
