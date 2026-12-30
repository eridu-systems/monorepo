-- | The tests of plain.
module Main (main) where

import DisplaySpec qualified
import MarkdownSpec qualified
import Test.Tasty qualified as Tasty
import TreeSpec qualified

main :: IO ()
main = Tasty.defaultMain (Tasty.testGroup "dub" [MarkdownSpec.tests, TreeSpec.tests, DisplaySpec.tests])
