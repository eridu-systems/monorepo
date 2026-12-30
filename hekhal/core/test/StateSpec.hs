-- | Tests of what is kept of a page's state, and taken back.
module StateSpec (tests) where

import Data.Aeson (Value (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Hekhal.Internal.State
import System.Timeout (timeout)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty, (===))

data Shelf = Shelf {label :: Text, jars :: Map Int Text, isFull :: Bool}
    deriving (Eq, Show, Generic)

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "State"
        [ testProperty "an edit of a text goes back and on again" \one other ->
            let (was, is) = (shelf (Text.pack one), shelf (Text.pack other))
                edits = differing was is
             in (foldr back is edits, foldl' (flip redone) was edits) === (was, is)
        , testCase "a letter in a long text is kept as a letter" $
            differing (shelf (Text.replicate 5000 "barley ")) (shelf (Text.replicate 2000 "barley " <> "x" <> Text.replicate 3000 "barley "))
                @?= [Edit{path = ["label"], around = Just (14000, 21000), was = Just (String ""), is = Just (String "x")}]
        , testCase "what somebody else changed since then stays" $
            map (\now -> foldr back (shelf now) (differing (shelf "oil") (shelf "oils"))) ["oils", "oils and wine", "wine"] @?= map shelf ["oil", "oils and wine", "wine"]
        , testCase "what can't be there any more is left out, and the rest of its field is there" $
            viewed (Map.fromList [(["jars", "1"], Just (String "beer")), (["jars", "2"], Just (Bool True)), (["lid"], Just Null), (["isFull"], Just (Bool True))]) (shelf "oil")
                @?= Shelf{label = "oil", jars = Map.singleton 1 "beer", isFull = True}
        , testCase "thousands of things in one field are there again in no time" do
            let many = Map.fromList [(number, Text.show number) | number <- [1 .. 20_000]]
                view = Map.fromList [(["jars", Text.show number], Just (String text)) | (number, text) <- Map.toList many]
            timeout 5_000_000 ((viewed view (shelf "")).jars @?= many) >>= (@?= Just ())
        ]
  where
    shelf label = Shelf{label, jars = Map.empty, isFull = False}
    differing one other = between ["label"] (valueAt one ["label"]) (valueAt other ["label"])
