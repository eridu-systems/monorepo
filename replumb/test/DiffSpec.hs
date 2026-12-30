-- | Tests of "Replumb.Diff".
module DiffSpec (tests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Diff
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

numbered :: Int -> Text
numbered count = Text.unlines (fmap (Text.pack . ("line " <>) . show) [1 .. count])

-- | The tests of the diff.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "diff"
        [ HUnit.testCase "equal texts have no hunks" do
            diff "a\nb\n" "a\nb\n" @?= []
        , HUnit.testCase "a change in the middle of a large text shows three lines of context, as a unified diff" do
            let old = numbered 4000
                new = Text.replace "line 2000\n" "changed\n" old
            show (diff old new)
                @?= unlines'
                    [ "@@ -1997,7 +1997,7 @@"
                    , " line 1997"
                    , " line 1998"
                    , " line 1999"
                    , "-line 2000"
                    , "+changed"
                    , " line 2001"
                    , " line 2002"
                    , " line 2003"
                    ]
        , HUnit.testCase "distant changes are separate hunks and near ones are one" do
            let old = numbered 100
                new = Text.replace "line 90\n" "" (Text.replace "line 10\n" "ten\n" old)
            fmap (\hunk -> (hunk.oldStart, hunk.oldCount, hunk.newStart, hunk.newCount)) (diff old new) @?= [(7, 7, 7, 7), (87, 7, 87, 6)]
            length (diff "1\n2\n3\n4\n5\n6\n7\n8\n" "x\n2\n3\n4\n5\n6\n7\ny\n") @?= 1
        , HUnit.testCase "additions to an empty text start at line zero" do
            show (diff "" "a\nb\n") @?= unlines' ["@@ -0,0 +1,2 @@", "+a", "+b"]
        , HUnit.testCase "hunks are shown one after another" do
            show (diff (numbered 30) (Text.replace "line 3\n" "" (Text.replace "line 28\n" "x\n" (numbered 30))))
                @?= unlines'
                    [ "@@ -1,6 +1,5 @@"
                    , " line 1"
                    , " line 2"
                    , "-line 3"
                    , " line 4"
                    , " line 5"
                    , " line 6"
                    , "@@ -25,6 +24,6 @@"
                    , " line 25"
                    , " line 26"
                    , " line 27"
                    , "-line 28"
                    , "+x"
                    , " line 29"
                    , " line 30"
                    ]
        ]
  where
    unlines' = Text.unpack . Text.intercalate "\n" . fmap Text.pack
