-- | Tests of sessions as pages. The fonts are the directory `$HEKHAL_FONTS`.
module Main (main) where

import ConversationSpec qualified
import Hekhal.Internal.Shape (loadFonts)
import ShownSpec qualified
import System.Environment (getEnv)
import Test.Tasty qualified as Tasty

main :: IO ()
main = do
    directory <- getEnv "HEKHAL_FONTS"
    fonts <- loadFonts directory
    Tasty.defaultMain (Tasty.testGroup "replumb" [ConversationSpec.tests directory, ShownSpec.tests fonts])
