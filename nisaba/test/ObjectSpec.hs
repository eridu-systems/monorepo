{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | Tests of the short form of objects, with a session's rules for literals.
module ObjectSpec (tests) where

import Control.Exception qualified as Exception
import Data.Aeson ((.=))
import Data.Text (Text)
import Nisaba
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

default (Text, Integer, Double)

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "objects"
        [ HUnit.testCase "objects, lists and what they are in become JSON" do
            let team = "FARM" :: Text
            valueOf [#team team, #title "Goats", #labels ["a", "b"], #filter [#state "open", #limit 5], #"in progress" True, #all [[#a 1.5], [#a Null]]]
                @?= json "{\"team\": \"FARM\", \"title\": \"Goats\", \"labels\": [\"a\", \"b\"], \"filter\": {\"state\": \"open\", \"limit\": 5}, \"in progress\": true, \"all\": [{\"a\": 1.5}, {\"a\": null}]}"
            valueOf ([] :: [Field]) @?= json "{}"
            valueOf [Field ("a" .= team)] @?= json "{\"a\": \"FARM\"}"
        , HUnit.testCase "a name that is there twice throws, however deep it is" do
            failed <- Exception.try @Failure (Exception.evaluate (length (show (valueOf [#filter [#priority 2, #priority 3]]))))
            either show show failed @?= "\"priority\" is there twice"
        ]
