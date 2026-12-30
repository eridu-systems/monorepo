-- | Tests of the tree that Markdown is read as.
module TreeSpec (tests) where

import Control.Exception qualified as Exception
import Data.Text qualified as Text
import Dub.Markdown (Markdown (..), literal, plainText)
import Dub.Markdown.Tree
import System.Timeout qualified as Timeout
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "the tree"
        [ HUnit.testCase "has the emphasis, code, breaks and raw HTML of a paragraph" do
            parse "a *b* **c** ~~d~~ `e`\nf\\\ng <i>h" @?= [Paragraph [Words "a ", Emphasis [Words "b"], Words " ", Strong [Words "c"], Words " ", Struck [Words "d"], Words " ", CodeSpan "e", SoftBreak, Words "f", LineBreak, Words "g ", HTML "<i>", Words "h"]]
        , HUnit.testCase "has roles of spans, code, headings and paragraphs" do
            parse "[a *b*]{.one .two} `x`{.haskell}" @?= [Paragraph [Roled ["one", "two"] [Words "a ", Emphasis [Words "b"]], Words " ", Roled ["haskell"] [CodeSpan "x"]]]
            parse "# A {.right}" @?= [RoledBlocks ["right"] [Heading 1 [Words "A"]]]
            parse "{.right}\na paragraph" @?= [RoledBlocks ["right"] [Paragraph [Words "a paragraph"]]]
        , HUnit.testCase "has no roles where attributes give none" do
            parse "[a]{#here}" @?= [Paragraph [Words "a"]]
        , HUnit.testCase "has lists, tight and loose, and what is in them" do
            parse "- a\n- b\n  - c" @?= [List Bullet True [[Paragraph [Words "a"]], [Paragraph [Words "b"], List Bullet True [[Paragraph [Words "c"]]]]]]
            parse "3. a\n\n4. b" @?= [List (Numbered 3) False [[Paragraph [Words "a"]], [Paragraph [Words "b"]]]]
        , HUnit.testCase "has tables with their alignments" do
            parse "| a | b |\n|---|--:|\n| 1 | *2* |" @?= [Table [Natural, Rightward] [[Words "a"], [Words "b"]] [[[Words "1"], [Emphasis [Words "2"]]]]]
        , HUnit.testCase "has quotes, code, rules and HTML blocks" do
            parse "> q\n\n```haskell\nx\n```\n\n---\n\n<div>\n</div>" @?= [Quote [Paragraph [Words "q"]], Code "haskell" "x\n", Rule, HTMLBlock "<div>\n</div>"]
        , HUnit.testCase "has bare URLs as links" do
            let address = "https://example.com/a_b_(c)?d=*e"
            parse (Markdown ("(see " <> address <> ").")) @?= [Paragraph [Words "(see ", Link address [Words address], Words ")."]]
            parse "[*https://a.org* b](https://b.org)" @?= [Paragraph [Link "https://b.org" [Emphasis [Words "https://a.org"], Words " b"]]]
        , HUnit.testCase "is read from a long message in good time" do
            let source = Text.replicate 20000 "some words* and `x` "
            finished <- Timeout.timeout 20_000_000 (Exception.evaluate (length (show (parse (literal source))) + Text.length (plainText (literal source))))
            HUnit.assertBool "in 20 seconds" (finished /= Nothing)
        ]
