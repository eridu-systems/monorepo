-- | The @merkavah-hekhal-spec@ suite.
module Main (main) where

import LogSpec qualified
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "merkavah-hekhal" [LogSpec.tests])
