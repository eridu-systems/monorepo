{-# LANGUAGE DeriveAnyClass #-}

-- | Tests of asking a value for its parts.
module ValueSpec (tests) where

import Control.Exception qualified as Exception
import Data.Aeson (FromJSON)
import Data.Either (isLeft)
import Data.Text (Text)
import GHC.Generics (Generic)
import Nisaba
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "values"
        [ HUnit.testCase "a key's value is found in objects, and is null where there is none" do
            [item ! "name" | item <- each (document ! "items"), item ! "price" == Number 0.25] @?= ["bolt"]
            document ! "items" ! "name" @?= Null
            document ! "none" ! "at" ! "all" @?= Null
            map (! "runs-on") (each (document ! "jobs")) @?= ["barn"]
        , HUnit.testCase "a value becomes any type that JSON can be read as" do
            (as (document ! "count"), map as (each (document ! "items"))) @?= (3 :: Int, [Item "bolt" 0.25, Item "nut" 3.5])
            failed <- Exception.try @Failure (Exception.evaluate (as @Int (document ! "items")))
            HUnit.assertBool "a list is no number" (isLeft failed)
        , HUnit.testCase "elements are found at any depth, and give their text" do
            let page = html "<ul><li><a href='/a'>One <b>bold</b></a></li><li tag='a'><p><a href='/b'>Two</a></p></li></ul>"
            [link ! "attributes" ! "href" | link <- every "a" page] @?= ["/a", "/b"]
            map textOf (every "li" page) @?= ["One bold", "Two"]
        ]

data Item = Item {name :: Text, price :: Double}
    deriving (Eq, Show, Generic)
    deriving anyclass (FromJSON)

document :: Value
document = json "{\"count\": 3, \"items\": [{\"name\": \"bolt\", \"price\": 0.25}, {\"name\": \"nut\", \"price\": 3.5}], \"jobs\": {\"build\": {\"runs-on\": \"barn\"}}}"
