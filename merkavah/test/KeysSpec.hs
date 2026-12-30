-- | Keys as text.
module KeysSpec (tests) where

import Data.Either (isLeft)
import Merkavah.Computer.Keys
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Keys"
        [ HUnit.testCase "letters are themselves, and keys are in angle brackets" do
            strokes "ab<Return>" @?= Right [Stroke [] (Character 'a'), Stroke [] (Character 'b'), Stroke [] Return]
            strokes "<Ctrl-Shift-Left><ctrl-a><Ctrl-->" @?= Right [Stroke [Ctrl, Shift] ArrowLeft, Stroke [Ctrl] (Character 'a'), Stroke [Ctrl] (Character '-')]
        , HUnit.testCase "a lone < is itself, and a key that there isn't is an error" do
            strokes "a < b" @?= Right (map (Stroke [] . Character) "a < b")
            strokes "<lt>b>" @?= Right (map (Stroke [] . Character) "<b>")
            HUnit.assertBool "" (isLeft (strokes "<Retrun>"))
        ]
