-- | Tests of what each format becomes.
module FormatsSpec (tests) where

import Control.Exception qualified as Exception
import Data.Aeson (Value)
import Data.Text (Text)
import Data.Text qualified as Text
import Nisaba (Failure (..), csv, html, json, jsonLines, toml, tsv, xml, yaml)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "formats"
        [ HUnit.testCase "JSON, and JSON lines with the number of a bad one" do
            jsonLines "{\"a\": 1}\n\n[2]\n" @?= json "[{\"a\": 1}, [2]]"
            jsonLines "1\n\n{\n" `failsWith` "JSON: line 3: "
        , HUnit.testCase "a byte order mark is no part of the text" do
            csv "\xfeff\&a\n1\n" @?= json "[{\"a\": \"1\"}]"
        , yamlTests
        , HUnit.testCase "TOML, with dates as strings" do
            toml "title = 'x'\n[a.b]\nn = 0x10\nf = 1.5\n[[list]]\nday = 2026-12-24\nat = 2026-12-24T01:02:03Z\n[[list]]\ntime = 07:30:00\n"
                @?= json "{\"title\": \"x\", \"a\": {\"b\": {\"n\": 16, \"f\": 1.5}}, \"list\": [{\"day\": \"2026-12-24\", \"at\": \"2026-12-24T01:02:03Z\"}, {\"time\": \"07:30:00\"}]}"
            toml "a = 1\na = 2\n" `failsWith` "TOML: 2:1: "
        , csvTests
        , xmlTests
        , HUnit.testCase "HTML, as leniently as a browser" do
            html "<!doctype html><UL class=a CLASS=b>\n<li>One &amp; <br>two<li>Three</ul><script>x < 1</script>"
                @?= json "[{\"tag\": \"ul\", \"attributes\": {\"class\": \"a\"}, \"children\": [{\"tag\": \"li\", \"attributes\": {}, \"children\": [\"One & \", {\"tag\": \"br\", \"attributes\": {}, \"children\": []}, \"two\"]}, {\"tag\": \"li\", \"attributes\": {}, \"children\": [\"Three\"]}]}]"
        ]

yamlTests :: Tasty.TestTree
yamlTests =
    Tasty.testGroup
        "YAML"
        [ HUnit.testCase "scalars by version 1.2: no and on are strings" do
            yaml "[no, on, y, true, False, null, ~, '1', 1, -1.5e3, 0x1f, 0o17, 007, .5, 1.2.3, 12:30, !!str 5, .inf]"
                @?= json "[\"no\", \"on\", \"y\", true, false, null, null, \"1\", 1, -1500, 31, 15, 7, 0.5, \"1.2.3\", \"12:30\", \"5\", \".inf\"]"
        , HUnit.testCase "block texts, nested blocks and keys that aren't strings" do
            yaml "on:\n  - run: |\n      a\n      b\n    folded: >\n      c\n      d\n1: {}\n"
                @?= json "{\"on\": [{\"run\": \"a\\nb\\n\", \"folded\": \"c d\\n\"}], \"1\": {}}"
        , HUnit.testCase "anchors, and mappings merged under the keys that are there" do
            yaml "base: &base {a: 1, b: 2}\nother: &other {b: 3, c: 4}\nboth:\n  <<: [*base, *other]\n  a: 0\nagain: *base\n"
                @?= json "{\"base\": {\"a\": 1, \"b\": 2}, \"other\": {\"b\": 3, \"c\": 4}, \"both\": {\"a\": 0, \"b\": 2, \"c\": 4}, \"again\": {\"a\": 1, \"b\": 2}}"
        , HUnit.testCase "one document is itself, several are an array, and none is null" do
            yaml "---\na: 1\n" @?= json "{\"a\": 1}"
            yaml "a: 1\n---\nb: 2\n" @?= json "[{\"a\": 1}, {\"b\": 2}]"
            yaml "" @?= json "null"
        , HUnit.testCase "a failure has its line" do
            yaml "a: 1\nb: [1, 2\n" `failsWith` "YAML: line 3: "
            yaml "a: 1\na: 2\n" `failsWith` "YAML: line 2: two keys \"a\""
            yaml "a: *b\n" `failsWith` "YAML: line 1: unknown alias *b"
        ]

csvTests :: Tasty.TestTree
csvTests =
    Tasty.testGroup
        "CSV"
        [ HUnit.testCase "cells are strings under the names of the first row" do
            csv "id,name\r\n007,x\r\n\r\n8,\r\n" @?= json "[{\"id\": \"007\", \"name\": \"x\"}, {\"id\": \"8\", \"name\": \"\"}]"
            tsv "a\tb\n1,5\t2" @?= json "[{\"a\": \"1,5\", \"b\": \"2\"}]"
            csv "" @?= json "[]"
        , HUnit.testCase "quoted cells hold separators, line breaks and quotes" do
            csv "a,b\n\"1,2\",\"say \"\"hi\"\"\nthere\"\n\"\",5\" x\n" @?= json "[{\"a\": \"1,2\", \"b\": \"say \\\"hi\\\"\\nthere\"}, {\"a\": \"\", \"b\": \"5\\\" x\"}]"
        , HUnit.testCase "a short row lacks its last keys, and a long one fails with its line" do
            csv "a,b\n1\n" @?= json "[{\"a\": \"1\"}]"
            csv "a,b\n\"x\ny\",1\n1,2,3\n" `failsWith` "CSV: line 4: 3 cells under 2 columns"
            csv "a,a\n" `failsWith` "CSV: line 1: two columns are named \"a\""
            csv "a\n\"x\n" `failsWith` "CSV: line 2: a quote that isn't closed"
        ]

xmlTests :: Tasty.TestTree
xmlTests =
    Tasty.testGroup
        "XML"
        [ HUnit.testCase "elements with their attributes and children in order, without the layout between them" do
            xml "<?xml version='1.0'?>\n<!DOCTYPE r [<!ENTITY e \"a>b\">]>\n<r xmlns:d=\"u\">\n  <d:a k = 'v&quot;'/>\n  <b>x &lt;&#65;&#x42;<!-- no --><![CDATA[<&>]]> <i>y</i></b>\n</r>\n"
                @?= json "{\"tag\": \"r\", \"attributes\": {\"xmlns:d\": \"u\"}, \"children\": [{\"tag\": \"d:a\", \"attributes\": {\"k\": \"v\\\"\"}, \"children\": []}, {\"tag\": \"b\", \"attributes\": {}, \"children\": [\"x <AB<&> \", {\"tag\": \"i\", \"attributes\": {}, \"children\": [\"y\"]}]}]}"
        , HUnit.testCase "what isn't well formed fails with its place" do
            xml "<a>\n<b></a>" `failsWith` "XML: line 2, column "
            xml "<a>&nbsp;</a>" `failsWith` "XML: line 1, column 10: unknown entity &nbsp;"
            xml "<a k='1' k='2'/>" `failsWith` "XML: line 1, column 17: two attributes named k"
            xml "<a/><b/>" `failsWith` "XML: line 1, column 5: "
        ]

failsWith :: Value -> Text -> IO ()
failsWith value start =
    Exception.try (Exception.evaluate value) >>= \case
        Left (Failure why) -> HUnit.assertBool (Text.unpack why) (start `Text.isPrefixOf` why)
        Right read' -> HUnit.assertFailure ("read as " <> show read')
