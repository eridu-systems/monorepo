-- | Runs facetious's test suite.
module Main (main) where

import ConnectionSpec qualified
import HandshakeSpec qualified
import IdentitySpec qualified
import KnownSpec qualified
import NamesSpec qualified
import ServeSpec qualified
import Test.Tasty (defaultMain, testGroup)
import XWingSpec qualified

main :: IO ()
main = defaultMain (testGroup "facetious" [XWingSpec.tests, IdentitySpec.tests, NamesSpec.tests, HandshakeSpec.tests, ConnectionSpec.tests, ServeSpec.tests, KnownSpec.tests])
