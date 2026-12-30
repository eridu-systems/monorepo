-- | X-Wing against the test vectors of its draft (spec/test-vectors.json of dconnolly/draft-connolly-cfrg-xwing-kem).
module XWingSpec (tests) where

import Data.Aeson (eitherDecodeFileStrict)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Facetious (newKeys)
import Facetious.Internal.XWing (KeyPair (..), PublicKey (..))
import Facetious.Internal.XWing qualified as XWing
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "X-Wing"
        [ testCase "agrees with the draft's test vectors" do
            vectors <- eitherDecodeFileStrict "test/xwing.json" >>= either fail pure
            length vectors @?= 3
            for_ (vectors :: [Map Text Text]) \vector -> do
                let field name = either error id (convertFromBase Base16 (encodeUtf8 (vector Map.! name))) :: ByteString
                    keys = XWing.fromSeed (convert (field "seed"))
                    (ciphertext, secret) = XWing.encapsulateWith keys.public (convert (field "eseed"))
                keys.public.encoded @?= field "pk"
                ciphertext @?= field "ct"
                convert secret @?= field "ss"
                fmap convert (XWing.decapsulate keys ciphertext) @?= Just (field "ss")
        , testCase "another key's ciphertext gives another secret" do
            keys <- newKeys
            other <- newKeys
            (ciphertext, secret) <- XWing.encapsulate other.public
            assertBool "the secrets are the same" (XWing.decapsulate keys ciphertext /= Just secret)
        ]
