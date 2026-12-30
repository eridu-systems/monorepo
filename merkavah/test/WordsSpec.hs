-- | Windows in words.
module WordsSpec (tests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Computer.Words
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | A thing that is held by a number.
thing :: Kind -> Text -> Int -> [Thing Int] -> Thing Int
thing kind name grip children = Thing{kind, name, states = [], grip, children}

block, row :: [Thing Int] -> Thing Int
block = thing Block "" 0
row = thing Row "" 0

says :: Text -> Thing Int
says name = thing Plain name 0 []

store :: Thing Int
store =
    block
        [ block [says "Search the ", thing Inline "" 0 [says "store"]]
        , block [thing (Field "field" "") "Search" 1 [], thing (Control "button") "Search" 2 [says "Search"], thing (Control "link") "Advanced Search" 3 []]
        , row [says "Barley", says "12 sacks", thing (Control "button") "Delete" 4 []]
        , row [says "Emmer", says "3 sacks", thing (Control "button") "Delete" 5 []]
        , thing (Control "checkbox") "Delete all" 6 []
        ]

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Words"
        [ HUnit.testCase "a window is its lines, with what can be used in brackets" do
            written store @?= "Search the store\n[field Search: ] [button Search] [Advanced Search]\nBarley | 12 sacks | [button Delete]\nEmmer | 3 sacks | [button Delete]\n[checkbox Delete all]\n"
        , HUnit.testCase "a name is the thing that has it, then the one that contains it" do
            meant Anything "advanced search" @?= Right 3
            meant Anything "Advanced" @?= Right 3
            meant ToWriteIn "Search" @?= Right 1
        , HUnit.testCase "more words say which: what it is, or what is around it" do
            meant Anything "Search button" @?= Right 2
            meant Anything "Delete Emmer" @?= Right 5
            meant Anything "Delete #1" @?= Right 4
        , HUnit.testCase "what fits two things names both, with what is around each" do
            meant Anything "Delete" @?= Left "\"Delete\" fits 2 things; say more of the one, or its number:\n  \"Delete #1\" [button Delete] in: Barley | 12 sacks | [button Delete]\n  \"Delete #2\" [button Delete] in: Emmer | 3 sacks | [button Delete]"
        , HUnit.testCase "what fits nothing says what is near" do
            meant ToWriteIn "Title" @?= Left "nothing to write in is called \"Title\"; there is [field Search: ]"
            meant Anything "Delete none of it" @?= Left "nothing here says \"Delete none of it\"; there is [button Delete], [button Delete], [checkbox Delete all]"
        , HUnit.testCase "a change is the lines that came and went, or the new text where that is shorter" do
            changed "a\nb\nb\nc\nthe rest\n" "a\nb\nc\nd\nthe rest\n" @?= "- b\n+ d\n"
            changed (Text.replicate 9 "gone\n") "new\n" @?= "new\n"
            changed "a\n" "a\n" @?= ""
        ]
  where
    meant wanted words' = (.grip) <$> named wanted words' store
