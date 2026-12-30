-- | Tests of what lays out scenes, which needs no window. The fonts are the directory `$HEKHAL_FONTS`.
module Main (main) where

import AppSpec qualified
import CursorSpec qualified
import Data.Text (Text)
import Data.Text qualified as Text
import DentSpec qualified
import Dub.Markdown (Markdown (..))
import GutterSpec qualified
import HeardSpec qualified
import Hekhal.Internal.Layout.Document
import Hekhal.Internal.Layout.Paragraph (Row (..), Setting (..), Span (..), set)
import Hekhal.Internal.Layout.Paragraph qualified as Paragraph
import Hekhal.Internal.Shape
import Hekhal.Scene
import InkSpec qualified
import LanesSpec qualified
import MercurySpec qualified
import NativeSpec qualified
import PointerSpec qualified
import ReadingSpec qualified
import RowSpec qualified
import SloshSpec qualified
import SpaceSpec qualified
import StateSpec qualified
import System.Environment (getEnv)
import Test.QuickCheck ((===))
import Test.QuickCheck qualified as QuickCheck
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit
import Test.Tasty.QuickCheck qualified as Tasty.QuickCheck
import TurnSpec qualified
import TypingSpec qualified

main :: IO ()
main = do
    directory <- getEnv "HEKHAL_FONTS"
    fonts <- loadFonts directory
    Tasty.defaultMain (Tasty.testGroup "core" [shaping fonts, paragraphs fonts, documents fonts, SpaceSpec.tests fonts, ReadingSpec.tests fonts, CursorSpec.tests fonts, NativeSpec.tests, StateSpec.tests, RowSpec.tests fonts, SloshSpec.tests, MercurySpec.tests, PointerSpec.tests, TurnSpec.tests, LanesSpec.tests, DentSpec.tests directory, GutterSpec.tests fonts, HeardSpec.tests fonts, InkSpec.tests fonts, AppSpec.tests directory, TypingSpec.tests directory])

prose, code :: Double -> Style
prose size = Style{face = Prose, size, weight = Regular, italic = False, underline = False, struck = False, wet = False, ink = Foreground, ground = Nothing}
code size = (prose size){face = Code}

shaping :: Fonts -> Tasty.TestTree
shaping fonts =
    Tasty.testGroup
        "Shape"
        [ HUnit.testCase "a pair is kerned" $
            HUnit.assertBool "AV is as wide as A and V" (width (prose 16) "AV" < width (prose 16) "A" + width (prose 16) "V")
        , HUnit.testCase "code is as wide as its characters" $
            width (code 16) "wide" @?= width (code 16) "iiii"
        , HUnit.testCase "bold is another font" $
            HUnit.assertBool "bold is as wide" (width (prose 16){weight = Bold} "hekhal" /= width (prose 16) "hekhal")
        , HUnit.testCase "a character that the font lacks is a fallback's" $
            [(glyph.character, glyph.index /= 0) | glyph <- shape fonts 16 (prose 16) "a⠋b"] @?= [(0, True), (1, True), (2, True)]
        , Tasty.QuickCheck.testProperty "each character has a place, in order, from the start to the end" $
            QuickCheck.forAll (Text.pack <$> QuickCheck.listOf (QuickCheck.elements "affiÅe\x301 “漢⠋🙂.")) \text ->
                let glyphs = shape fonts 16 (prose 16) text
                    places = offsets fonts 16 (prose 16) text
                    close one other = abs (one - other) < 1e-6
                 in QuickCheck.counterexample (show places) (length places == Text.length text + 1 && take 1 places == [0] && and (zipWith (<=) places (drop 1 places)) && close (last places) (sum (map (.advance) glyphs)))
        ]
  where
    width :: Style -> Text -> Double
    width style = sum . map (.advance) . shape fonts style.size style

paragraphs :: Fonts -> Tasty.TestTree
paragraphs fonts =
    Tasty.testGroup
        "Paragraph"
        [ Tasty.QuickCheck.testProperty "the rows are the line" $
            someLine \setting width spans ->
                let rows = set fonts setting width spans
                    text = Text.concat [Text.dropWhileEnd (== '\xAD') (foldMap (.text) row.runs) | row <- rows]
                    starts = scanl (+) 0 [Text.length (Text.dropWhileEnd (== '\xAD') (foldMap (.text) row.runs)) | row <- rows]
                 in (text, map (.from) rows) === (foldMap (.text) spans, take (length rows) starts)
        , Tasty.QuickCheck.testProperty "no row is wider than the width" $
            someLine \setting width spans ->
                let extents = map (.extent) (set fonts setting width spans) in QuickCheck.counterexample (show extents) (all (<= width + 1e-6) extents)
        , Tasty.QuickCheck.testProperty "a row extends to where its last run ends" $
            someLine \setting width spans ->
                QuickCheck.conjoin [QuickCheck.counterexample (show row) (abs (row.extent - (left + Paragraph.naturalWidth fonts [Span style (Text.stripEnd text) Nothing])) < 12) | row <- set fonts setting width spans, Run{left, style, text} <- take 1 (reverse row.runs), Text.any (/= ' ') text]
        , HUnit.testCase "punctuation hangs out of the edges" $ do
            let rows = set fonts Flush 300 [Span (prose 16) (Text.unwords (replicate 40 "“quoted,”")) Nothing]
            [left < 0 | row <- rows, Run{left} <- take 1 row.runs] @?= map (const True) rows
        , HUnit.testCase "the ink of letters is at the edges" $ do
            let rows = set fonts Flush 300 [Span (prose 16) sentence Nothing]
                lefts = [run.left | row <- rows, run <- take 1 row.runs]
            HUnit.assertBool (show lefts) (all (<= 0) lefts && any (< -0.5) lefts)
        , HUnit.testCase "prose is flush to both edges" $
            let rows = set fonts Flush 600 [Span (prose 16) sentence Nothing]
             in HUnit.assertBool (show (map (.extent) rows)) (length rows > 3 && all (\row -> abs (row.extent - 600) < 0.01) (init rows))
        , HUnit.testCase "no space is stretched to more than twice its width, and none in code at all" $
            [ (width, foldMap (.text) row.runs)
            | width <- [200, 220 .. 700]
            , row <- set fonts Flush width statement
            , (run, next) <- zip row.runs (drop 1 row.runs)
            , let wide = next.left - run.left - Paragraph.naturalWidth fonts [Span run.style run.text Nothing]
            , wide > 1.01 * (if run.style.face == Code then 0 else Paragraph.naturalWidth fonts [Span run.style " " Nothing])
            ]
                @?= []
        , HUnit.testCase "code breaks at its spaces, or after its punctuation, and never with a hyphen" $ do
            let ends = [Text.strip (Text.concat [run.text | run <- take 1 (reverse row.runs), run.style.face == Code]) | width <- [120, 130 .. 500], row <- set fonts Flush width statement]
            HUnit.assertBool (show ends) (all (`elem` ends) ["Chat.monitor", "[\"general\"]"] && not (any ("\xAD" `Text.isSuffixOf`) ends))
            [foldMap (.text) row.runs | row <- set fonts Flush 140 [Span (code 14) "Merkavah.Hekhal.Speaking" Nothing]] @?= ["Merkavah.Hekhal.", "Speaking"]
        ]
  where
    statement = [Span (prose 16) "This is goat 5, joining " Nothing, Span (code 14) "Chat.monitor [\"general\"] Chat.defaultRoute" Nothing, Span (prose 16) " in the reed's hut, so that whatever is said in the channel wakes it." Nothing]
    sentence = Text.unwords (replicate 3 "Every representation of a paragraph is measured before any of its rows is broken, which makes the whole even.")
    someLine property =
        QuickCheck.forAll (QuickCheck.elements [Flush, Ragged]) \setting -> QuickCheck.forAll (QuickCheck.choose (40, 400)) \width -> QuickCheck.forAll (QuickCheck.listOf (Span <$> QuickCheck.elements [prose 16, code 14, (prose 16){weight = Bold}] <*> someText <*> pure Nothing)) \spans -> property setting width spans
    someText = Text.concat <$> QuickCheck.listOf (QuickCheck.elements ["representation ", "of ", "a ", "  ", "https://example.com/a/b?c=d", " ", "half-measured", "“quoted”, ", "supercalifragilisticexpialidocious", "/etc/nixos "])

documents :: Fonts -> Tasty.TestTree
documents fonts =
    Tasty.testGroup
        "Document"
        [ HUnit.testCase "blocks are the text, in order" $
            shown 400 "# Title\n\nSome *words*\nand more\n\n- one\n- two\n\n1. first\n\n| a | b |\n|---|---|\n| c | d |\n\n```\nx\ty\n```" @?= ["Title\n", "Some words and more\n", "• one\n", "• two\n", "1. first\n", "a\n", "b\n", "c\n", "d\n", "x       y\n"]
        , HUnit.testCase "a paragraph is at the side that it asks for" $ do
            let ends text = [(place.left, place.left + place.width) | block <- document fonts 300 (baseStyle 16) (Markdown text), Line{place} <- block.items]
                near one other = abs (one - other) < 0.01
                rights = ends ("{.right}\n**lusab** " <> Text.replicate 30 "words ")
            HUnit.assertBool (show rights) (length rights > 1 && all (near 300 . snd) rights)
            map fst (ends "{.left}\nlusab") @?= map fst (ends "lusab")
            HUnit.assertBool "as wide as its text" (near (naturalWidth fonts (baseStyle 16) (Markdown "{.right}\nlusab")) (naturalWidth fonts (baseStyle 16) (Markdown "lusab")))
        , HUnit.testCase "quiet text is thin, a block or part of a line" $
            [(run.text, run.style.weight) | block <- document fonts 300 (baseStyle 16) (Markdown "{.quiet}\nall\n\nor [some]{.quiet}"), Line{runs} <- block.items, run <- runs, run.text /= "\n"] @?= [("all", Thin), ("or ", Regular), ("some", Thin)]
        , HUnit.testCase "a text is on one row in the width that it says it needs" $
            [text | text <- ["14:36", "15:11", "**lusab**", "ninshubur", "`code`", "two words", "{.right}\n14:49", "{.right}\n`14:49`"], length (document fonts (naturalWidth fonts (baseStyle 15) (Markdown text)) (baseStyle 15) (Markdown text)) /= 1 || length [() | block <- document fonts (naturalWidth fonts (baseStyle 15) (Markdown text)) (baseStyle 15) (Markdown text), Line{} <- block.items] /= 1] @?= []
        , HUnit.testCase "lines are as high as their font has them, with nothing between blocks" $
            let high = lineHeight fonts (baseStyle 16) in [block.height | block <- document fonts 300 (baseStyle 16) (Markdown "a\n\n> b\n\n- c\n\n- d\n\n```\ne\n```\n\n---\n\n| f |\n|---|")] @?= replicate 4 high <> map (.height) (source fonts 300 16 "e") <> [2 * columnGap 16 + 1, high]
        , HUnit.testCase "a long text is laid out no further than it is seen" $
            length (take 3 (document fonts 400 (baseStyle 16) (Markdown ("```\n" <> Text.replicate 100000 "a line\n" <> "```")))) @?= 3
        , HUnit.testCase "a table fits the width" $
            let wide = Text.unwords (replicate 30 "word")
                rights = [place.left + place.width | block <- document fonts 300 (baseStyle 16) (Markdown ("| a | b |\n|---|---|\n| " <> wide <> " | " <> wide <> " |")), Line{place} <- block.items]
             in HUnit.assertBool (show (maximum rights)) (maximum rights <= 300.001)
        , Tasty.QuickCheck.testProperty "shares fit, and what fits is as wide as it can use" $
            QuickCheck.forAll (QuickCheck.listOf1 (QuickCheck.choose (0, 100))) \least -> QuickCheck.forAll (QuickCheck.vectorOf (length least) (QuickCheck.choose (0, 300))) \more -> QuickCheck.forAll (QuickCheck.choose (1, 1000)) \width ->
                let most = zipWith (+) least more
                    widths = shares width least most
                 in sum widths <= width + 1e-6 && (sum most > width || widths == most)
        ]
  where
    shown width markdown = [foldMap (.text) runs | block <- document fonts width (baseStyle 16) markdown, Line{runs} <- block.items]
