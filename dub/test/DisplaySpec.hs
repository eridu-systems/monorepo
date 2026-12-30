-- | Tests of how values show themselves.
module DisplaySpec (tests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Dub
import Shared
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "showing values"
        [ HUnit.testCase "a value is the Markdown of its instance" do
            toMarkdown (Name "a_") @?= "*a\\_*"
        , HUnit.testCase "text of a line is itself, and of several a code block, which reads back the same" do
            toMarkdown ("2 * 3\n" :: Text) @?= "2 \\* 3"
            let listing = "1: foo_bar *\n2:     baz" :: Text
            toMarkdown listing @?= Markdown (Text.concat ["```\n", listing, "\n```"])
            plainText (toMarkdown listing) @?= listing
        ]
