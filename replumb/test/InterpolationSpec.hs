-- | Tests of the @#{…}@ interpolations of the quotations.
module InterpolationSpec (tests) where

import Replumb.Internal.Interpolation
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of the interpolation.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "interpolation"
        [ HUnit.testCase "##{ is a literal #{, not an interpolation" do
            parseInterpolation "## a ##{b} c" @?= Right [Literal "## a #{b} c"]
        , HUnit.testCase "#{expression} is a piece, with where its expression starts, and what has a dollar sign is text" do
            parseInterpolation "a #{b} $$#{c.d} ${HOME} $(pwd) $" @?= Right [Literal "a ", Interpolated 4 "b", Literal " $$", Interpolated 11 "c.d", Literal " ${HOME} $(pwd) $"]
        , HUnit.testCase "an expression ends at the brace that matches its own, braces in strings aside" do
            parseInterpolation "#{f (R {a = 1}) \"}\" } rest" @?= Right [Interpolated 2 "f (R {a = 1}) \"}\" ", Literal " rest"]
        , HUnit.testCase "an interpolation that isn't closed is refused" do
            parseInterpolation "x #{y" @?= Left (2, "a #{ is never closed by a }")
        , HUnit.testCase "a block's common indentation, a blank first line and a whitespace last line are dropped, and each character keeps its offset" do
            let block = "\n    ab\n      c\n\n    d\n  "
                dedented = dedent block
            fmap snd dedented @?= "ab\n  c\n\nd"
            [block !! offset | (offset, _) <- dedented] @?= fmap snd dedented
        , HUnit.testCase "a block that starts after the opening keeps its indentation" do
            fmap snd (dedent "    ab\n      c") @?= "    ab\n      c"
        , HUnit.testCase "a bar, a backslash and a bracket is a bar and a bracket, and each further backslash is one fewer" do
            fmap snd (unescapeClosing (zip [0 ..] "a |\\] b |\\\\] c \\] |]")) @?= "a |] b |\\] c \\] |]"
        , HUnit.testCase "a blank line before the closing one is a trailing newline" do
            fmap snd (dedent "\n    one\n\n") @?= "one\n"
        , HUnit.testCase "whole lines keep the line break before a closing line, and each character its offset" do
            let block = "\n    one\n      two\n  "
                whole = dedentLines block
            fmap snd whole @?= "one\n  two\n"
            [block !! offset | (offset, _) <- whole] @?= fmap snd whole
            [fmap snd (dedentLines text) | text <- ["one", "one\n", "\none", "", "\n", "\n  ", "\n\n"]] @?= ["one", "one\n", "one", "", "", "", "\n"]
        ]
