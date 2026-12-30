-- | Where a formula's glyphs and rules come to stand, and which sources aren't read.
module Main (main) where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Formula
import Test.QuickCheck (Gen, chooseInt, elements, forAll, resize, sized, vectorOf, (===))
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main =
    defaultMain $
        testGroup
            "formula"
            [ testCase "a letter stands on the baseline" $
                fmap (.marks) (formula Inline 10 "x") @?= Just [Mark 0 0 Nothing (Glyph (Just "KaTeX_Math-Italic.ttf") 10 'x')]
            , testCase "a fraction has a rule above the baseline and between its numbers" $ do
                let marks = foldMap (.marks) (formula Display 10 "\\frac12")
                    tops = [top | character <- "12", Mark{top, shape = Glyph{character = this}} <- marks, this == character]
                    rules = [top | Mark{top, shape = Rule{}} <- marks]
                assertBool (show marks) (length marks == 3 && and (zipWith (<) (take 1 tops <> rules <> [0]) (rules <> [0] <> drop 1 tops)))
            , testCase "it is taller on a line of its own" $
                assertBool "" (fmap (.height) (formula Display 10 "\\sum_{i=1}^n i") > fmap (.height) (formula Inline 10 "\\sum_{i=1}^n i"))
            , testCase "only what has a colour of its own has one" $
                fmap (map (.color) . (.marks)) (formula Inline 10 "x\\textcolor{#ff0000}{y}\\textcolor{black}{z}") @?= Just [Nothing, Just (Color 255 0 0), Just (Color 0 0 0)]
            , testCase "a character is the one that the font has it under" $
                fmap (map (.shape) . (.marks)) (formula Inline 10 "𝐀") @?= Just [Glyph (Just "KaTeX_Main-Bold.ttf") 10 'A']
            , testCase "an alphabet reaches what is under an accent" $
                assertBool "" (Just "KaTeX_Main-Bold.ttf" `elem` [file | Mark{shape = Glyph{file, character = 'x'}} <- foldMap (.marks) (formula Inline 10 "\\mathbf{\\hat{x}}")])
            , testCase "what KaTeX's fonts lack is in no file" $
                fmap (map (.shape) . (.marks)) (formula Inline 10 "\\text{山}") @?= Just [Glyph Nothing 10 '山']
            , testGroup
                "it can't read"
                [ testCase (Text.unpack (Text.take 20 source)) (assertBool "" (isNothing (formula Inline 10 source)))
                | source <- ["\\frac{1", "\\goat{x}", "x^2^3", "\\left( x", "x\0y", "\\begin{matrix} a", "\\def\\a{\\a\\a}\\a", Text.replicate 100000 "{"]
                ]
            , testProperty "it scales" $ \(source :: Int) ->
                fmap (.width) (formula Inline 20 (Text.pack (show source))) === fmap ((* 2) . (.width)) (formula Inline 10 (Text.pack (show source)))
            , testProperty "nonsense doesn't end the program" $ forAll nonsense \source -> formula Display 10 source == formula Display 10 source
            , testCase "columns that nothing is in take no memory" $
                assertBool "" (isJust (formula Display 10 "\\begin{alignat}{99999999999}x&=y\\end{alignat}"))
            , testCase "a formula is read after one that isn't" $ assertBool "" (isNothing (formula Inline 10 "}") && isJust (formula Inline 10 "x"))
            ]

nonsense :: Gen Text
nonsense = resize 40 $ sized \size -> chooseInt (0, size) >>= fmap Text.concat . (`vectorOf` elements pieces)

pieces :: [Text]
pieces = ["{", "}", "[", "]", "^", "_", "&", "\\\\", "\\", "$", "%", "#1", "~", "'", " ", "x", "1", "-9999999em", "é", "🐐", "\\frac", "\\sqrt", "\\left(", "\\right.", "\\begin{matrix}", "\\end{matrix}", "\\begin{array}{c|c}", "\\end{array}", "\\text", "\\color{red}", "\\rule", "\\def\\a", "\\a", "\\hline", "\\sum", "\\limits", "\\hat", "\\underbrace", "\\operatorname", "\\ce", "\\not", "\\middle|", "\\kern"]
