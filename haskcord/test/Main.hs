-- | Runs haskcord's test suite.
module Main (main) where

import DestinationSpec qualified
import MirrorSpec qualified
import SendSpec qualified
import Test.Tasty (defaultMain, testGroup)
import TextSpec qualified

main :: IO ()
main = defaultMain (testGroup "haskcord" [TextSpec.tests, DestinationSpec.tests, MirrorSpec.tests, SendSpec.tests])
