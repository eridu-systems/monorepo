-- | Which frames of a video are shown.
module MovementSpec (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (nub, sort)
import Merkavah.Movement (whereItMoves)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
    testGroup
        "the frames of a filmstrip"
        [ testProperty "are at most so many, in order, with the first and the last" $ forAll (choose (2, 9)) \most -> forAll (listOf1 (goose <$> choose (0, 40))) \frames ->
            let chosen = whereItMoves most frames
             in length chosen <= most .&&. chosen === sort (nub chosen) .&&. take 1 chosen === [0] .&&. drop (length chosen - 1) chosen === [length frames - 1]
        , testCase "are where the goose walks, not where it stands" do
            whereItMoves 6 (map goose (replicate 50 0 <> [10, 20, 30, 40] <> replicate 50 40)) @?= [0, 50, 51, 52, 53, 103]
        , testCase "of a picture that only flickers are the first and the last" do
            whereItMoves 6 (take 60 (cycle [ByteString.replicate 100 100, ByteString.replicate 100 103])) @?= [0, 59]
        , testCase "show a fade, though it is slow" do
            length (whereItMoves 5 [ByteString.replicate 100 shade | shade <- [0 .. 100]]) @?= 5
        ]

-- | A white picture with a black goose so far along.
goose :: Int -> ByteString
goose at = ByteString.replicate at 255 <> ByteString.replicate 10 0 <> ByteString.replicate (90 - at) 255
