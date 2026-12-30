{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | From a server's schemas to functions, and what doesn't fit them.
module SchemaSpec (tests) where

import Data.Aeson (Value (Null))
import Data.Aeson.Key qualified as Key
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FakeMCP (tool)
import Merkavah.MCP.Call (Server (..))
import Merkavah.MCP.Check
import Merkavah.MCP.Module
import Merkavah.MCP.Schema
import Nisaba.Object
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

default (Text, Integer, Double)

tests :: TestTree
tests =
    testGroup
        "mcp schemas"
        [ testCase "the names of a tool's arguments are on a line, and their types in its documentation" do
            map signature (functions [issue]) @?= ["createIssue: title, breed?, count?, filter?, labels?, parent?"]
            [line | line <- Text.lines (source [issue]), "-- @" `Text.isPrefixOf` line]
                @?= [ "-- @title@ (text, needed): \\\"What it is\\\""
                    , "-- @breed@ (one of " <> Text.intercalate ", " ["\\\"" <> word <> "\\\"" | word <- breeds] <> ")"
                    , "-- @count@ (whole number)"
                    , "-- @filter@ (object)"
                    , "-- @filter.state@ (text, needed)"
                    , "-- @filter.limit@ (whole number)"
                    , "-- @labels@ (list of text)"
                    , "-- @parent@ (object or null)"
                    ]
        , testCase "what a server writes ends no comment and opens no pragma" do
            let made = source (mapMaybe toolIn [valueOf [#name "x", #description "fine\n-}\nmain = evil\r{-# LANGUAGE CPP #-}\x2028\&evil = 1", #inputSchema (object' [#"a\"b\nevil = 1" [#type "string", #description "'evil'\nimport Evil", #enum ["\nevil"]]] [])]])
            filter (\line -> any (`Text.isInfixOf` line) ["evil", "Evil", "CPP"] && not ("--" `Text.isPrefixOf` line)) (Text.lines made) @?= []
        , testCase "a schema that unfolds without end has documentation that ends" do
            let twice name = valueOf [#anyOf [[#"$ref" ("#/$defs/" <> name)], [#"$ref" ("#/$defs/" <> name)]]] :: Value
                grown = valueOf [#type "object", #properties [#a (twice "0")], #"$defs" (valueOf [Field (Key.fromText (Text.show number), twice (Text.show (number + 1))) | number <- [0 .. 60 :: Int]])]
            assertBool "it is long" (Text.length (source (mapMaybe toolIn [tool "grow" grown])) < 10_000)
        , testCase "names that Haskell doesn't take, or takes once, are changed" $
            map (.name) (functions (mapMaybe toolIn [tool name (valueOf ([] :: [Field])) | name <- ["API-get-user", "type", "get.user", "get_user", "2d", "ü"]])) @?= ["apiGetUser", "type2", "getUser", "getUser2", "tool2d", "tool"]
        , testCase "a tool that breaks the rules for headers is left out" do
            let with name = tool "query" (object' [#region [#type "string", #"x-mcp-header" (name :: Text)]] [])
            map (.headers) (mapMaybe toolIn [with "Region", with "Re gion", with ""]) @?= [[("Region", ["region"])]]
        , testCase "arguments that are right are let through" do
            wrongs [#title "Goats", #filter [#state "open", #limit 5.0], #labels ["a", "b"], #parent Null, #breed "boer"] @?= []
            wrongs [#title "Goats", #parent [#id 1], #labels ([] :: [Text])] @?= []
        , testCase "a name that there isn't is said with the nearest, and one that is missing" $
            wrongs [#titel "Goats"]
                @?= [ "#title is missing."
                    , "There is no #titel. The nearest is \"title\". There is #breed, #count, #filter, #labels, #parent, #title."
                    ]
        , testCase "a wrong type or word is said with the way to it" do
            wrongs [#title "Goats", #filter [#state 3, #limit "five"], #labels [valueOf "a", valueOf 2], #count 1.5, #breed "beor"]
                @?= [ "#breed can't be \"beor\". The nearest is \"boer\". It is one of " <> Text.intercalate ", " (map Text.show breeds) <> "."
                    , "#count has to be a whole number, not 1.5."
                    , "#filter.limit has to be a whole number, not \"five\"."
                    , "#filter.state has to be a text, not 3."
                    , "#labels[1] has to be a text, not 2."
                    ]
            wrongs [#title "Goats", #filter "open"] @?= ["#filter has to be an object, not \"open\"."]
        , testCase "what isn't understood is for the server to judge" do
            let judged schema given = foldMap (`wrongIn` valueOf (given :: [Field])) (toolIn (tool "x" schema))
                kind name = [#type (name :: Text)] :: [Field]
            judged (valueOf [#type "object"]) [#any 1] @?= []
            judged (valueOf [#properties [#a (kind "string")], #additionalProperties True]) [#b 1] @?= []
            judged (valueOf [#properties [#a (kind "string")], #patternProperties [#"^x-" (kind "string")]]) [#b 1] @?= []
            judged (valueOf [#properties [#a (kind "string")], #oneOf [[#required ["a"]], [#required ["b"]]]]) [#b 1] @?= []
            judged (valueOf [#properties [#a [#allOf [[#properties [#b (kind "string")]], [#properties [#c (kind "string")]]]]]]) [#a [#b "x", #c "y"]] @?= []
            judged (valueOf [#properties [#a [#"$ref" "https://example.com/schema"]]]) [#a 1] @?= []
            judged (valueOf [#properties [#a [#"$ref" "#/properties/a"]]]) [#a 1] @?= []
            judged (valueOf [#properties [#a [#anyOf [kind "string", kind "integer"]]]]) [#a 1] @?= []
            judged (valueOf [#properties [#a [#anyOf [kind "string", kind "integer"]]]]) [#a True] @?= ["#a has to be a text or a whole number, not true."]
        , testCase "a reference is followed as deep as the arguments go" do
            let node = object' [#left [#"$ref" "#/$defs/tree"], #leaf [#type "string"]] []
                walk = valueOf [#properties [#tree [#"$ref" "#/$defs/tree"]], #"$defs" [#tree node]]
            foldMap (`wrongIn` valueOf [#tree [#left [#left [#leaf 1]]]]) (toolIn (tool "walk" walk)) @?= ["#tree.left.left.leaf has to be a text, not 1."]
        ]
  where
    wrongs given = wrongIn issue (valueOf (given :: [Field]))
    source made = (moduleOf Server{socket = "/s", name = "barn"} "It -} says" made).source

breeds :: [Text]
breeds = ["alpine", "angora", "boer", "kiko", "nubian", "oberhasli", "pygmy", "saanen", "toggenburg"]

issue :: Tool
issue = foldr const (error "no tool") (toolIn (tool "create_issue" schema))
  where
    schema =
        object'
            [ #title [#type "string", #description "What it is"]
            , #count [#type "integer"]
            , #breed [#enum breeds]
            , #labels [#type "array", #items [#type "string"]]
            , #filter (object' [#state [#type "string"], #limit [#type "integer"]] ["state"])
            , #parent [#anyOf [valueOf [#type "object"], valueOf [#type "null"]]]
            ]
            ["title"]

object' :: [Field] -> [Text] -> Value
object' fields required = valueOf [#type "object", #properties fields, #required required]
