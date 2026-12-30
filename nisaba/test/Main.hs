-- | The tests of nisaba.
module Main (main) where

import FormatsSpec qualified
import GHC.IO.Encoding qualified as Encoding
import ObjectSpec qualified
import Test.Tasty qualified as Tasty
import ValueSpec qualified

main :: IO ()
main = Encoding.setLocaleEncoding Encoding.utf8 >> Tasty.defaultMain (Tasty.testGroup "nisaba" [FormatsSpec.tests, ObjectSpec.tests, ValueSpec.tests])
