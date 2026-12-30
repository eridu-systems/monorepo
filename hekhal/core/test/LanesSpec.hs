-- | Tests of branches side by side.
module LanesSpec (tests) where

import Hekhal.Internal.Lanes
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Lanes"
        [ HUnit.testCase "forks are to the right of what they leave, the last one nearest, and those from one entry in the order they were begun" $
            lanes "main" first @?= Lanes "main" [] [Road "late" "5", Road "early" "3", Road "early's" "3", Road "again" "3"]
        , HUnit.testCase "a lane is parted from each other one where the first of them leaves what they share" $ do
            lanes "late" first @?= Lanes "late" [Road "main" "5"] [Road "early" "3", Road "early's" "3", Road "again" "3"]
            lanes "early's" first @?= Lanes "early's" [Road "early" "8", Road "late" "3", Road "main" "3"] [Road "again" "3"]
        , HUnit.testCase "a log that doesn't fork is alone, as one is that isn't among them" $
            map (`lanes` Branch "main" []) ["main", "other"] @?= [Lanes "main" [] [], mempty]
        , HUnit.testCase "as many are beside each other as there is room for, those on the left first" $ do
            let shown here width = map (\(place, road) -> (place, road.to)) (beside (columnIn 10 width (lanes here first)))
            map (shown "late") [600, 1200, 1700, 9000] @?= [[], [(-1, "main")], [(-1, "main"), (1, "early")], [(-1, "main"), (1, "early"), (2, "early's"), (3, "again")]]
            shown "main" 1200 @?= [(1, "late")]
        ]
  where
    first = Branch "main" [("3", Branch "early" [("8", Branch "early's" [])]), ("3", Branch "again" []), ("5", Branch "late" [])]
