-- | Tests of "Replumb.Text".
module TextSpec (tests) where

import Control.Exception qualified as Exception
import Data.Aeson qualified as Aeson
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Text
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

newtype Pair = Pair Text
    deriving (Eq)
    deriving (Show, IsString, Aeson.ToJSON, Aeson.FromJSON) via AsText Pair

instance ToText Pair where
    toText (Pair letters) = letters

instance FromText Pair where
    fromText letters
        | Text.length letters == 2 = Right (Pair letters)
        | otherwise = Left ("not a pair: " <> letters)

-- | The tests of the text conversions.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "text conversions"
        [ HUnit.testCase "a value is shown as the literal that reads it back, in lists too" do
            show (Pair "ab") @?= "\"ab\""
            show [Pair "ab", Pair "cd"] @?= "[\"ab\",\"cd\"]"
            fromString (read (show (Pair "ab"))) @?= Pair "ab"
        , HUnit.testCase "a literal that isn't a value throws why" do
            Exception.try (Exception.evaluate (("abc" :: Pair) == "abc")) >>= \case
                Left (Exception.ErrorCall why) -> why @?= "not a pair: abc"
                Right _ -> HUnit.assertFailure "a literal that isn't a pair was one"
        , HUnit.testCase "a value is JSON as its text, and only text that is a value reads back" do
            Aeson.encode (Pair "ab") @?= "\"ab\""
            Aeson.decode "\"ab\"" @?= Just (Pair "ab")
            Aeson.decode "\"abc\"" @?= (Nothing :: Maybe Pair)
        , HUnit.testCase "maybeFromText is the value, if the text is one" do
            maybeFromText "ab" @?= Just (Pair "ab")
            maybeFromText "abc" @?= (Nothing :: Maybe Pair)
        ]
