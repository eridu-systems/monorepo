-- | Tests of the dents in a page.
module DentSpec (tests) where

import Data.List (tails)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Dub.Markdown (Markdown (..))
import Hekhal.Internal.Body (Widget (body))
import Hekhal.Internal.Dent
import Hekhal.Internal.Layout.Document (Block (..), baseStyle, document)
import Hekhal.Internal.Layout.Paragraph (Span (..), naturalWidth)
import Hekhal.Internal.Layout.Space (itemsIn, scene, showing, sized, space)
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Shape (loadFonts)
import Hekhal.Scene
import Hekhal.Widget (Editable (..), List (..))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: FilePath -> Tasty.TestTree
tests directory =
    Tasty.testGroup
        "Dent"
        [ HUnit.testCase "a paragraph full of links is set as it would be without, and what stands beside one is out of its dent" $ do
            fonts <- loadFonts directory
            let said = "See [the brewers' list](a:1), [the boats at the quay](a:2),[here](a:3)[there](a:4) [too](a:6) and [@Dumuzi](a:5)."
                blocks = document fonts 300 (baseStyle 15) (Markdown said)
                without = document fonts 300 (baseStyle 15) (Markdown "See the brewers' list, the boats at the quay,herethere too and @Dumuzi.")
                lines' = concatMap (.items) blocks
                outlines = map (.outline) (concatMap linksOf lines')
                wide run text = naturalWidth fonts [Span run.style text Nothing]
                plain = [Rectangle (run.left + wide run blank) (place.top + 1) (wide run (Text.stripEnd word)) 16 | Line{place, runs} <- lines', run <- runs, run.lead == Nothing, let (blank, word) = Text.span (== ' ') run.text, Text.strip word /= ""]
                -- it is tight around a word that something follows at once
                overlap one other = min (one.left + one.width) (other.left + other.width) - max one.left other.left > 1.01 && min (one.top + one.height) (other.top + other.height) - max one.top other.top > 0.01
            map (foldMap (.text) . (.runs)) lines' @?= map (foldMap (.text) . (.runs)) (concatMap (.items) without)
            -- but for how the letters at its ends would be drawn together
            HUnit.assertBool "a line is wider" (and (zipWith (\one other -> abs (one.place.width - other.place.width) < 1.5) lines' (concatMap (.items) without)))
            HUnit.assertBool "there are no links" (length outlines >= 6)
            [(one, other) | one : others <- tails outlines, other <- others <> plain, overlap one other] @?= []
        , HUnit.testCase "glass over a link and nothing else fills its dent" $ do
            let line = Line (Rectangle 0 0 150 18) 14 0 [Run 0 (baseStyle 15) "ask " Nothing, Run 34 (baseStyle 15) "Nammu" (Just (To "test:nammu")), Run 74 (baseStyle 15) ", or not" Nothing]
                pane = Pane (Frame "" (Rectangle 0 0 400 400) 0) (Map.singleton 0 line)
            map (glassIn pane . pure) [Rectangle 34 0 40 18, Rectangle 34 0 20 18, Rectangle 0 0 150 18] @?= [[Rectangle 31 0.5 44 17], [Rectangle 28 (-2) 32 22], [Rectangle (-6) (-2) 162 22]]
        , HUnit.testCase "at an end of its line a dent has the room that glass has there" $ do
            let line = Line (Rectangle 0 0 40 18) 14 0 [Run 0 (baseStyle 15) "Go on" (Just Acts), Run 40 (baseStyle 15) "\n" Nothing]
            map (.outline) (linksOf line) @?= [Rectangle (-6) 0.5 52 17]
        , HUnit.testCase "a button that begins with a box has only that in a dent, and a click on its words is one on it" $ do
            let line = Line (Rectangle 0 0 90 18) 14 0 [Run 0 (baseStyle 16) "☐ Another" (Just Acts), Run 90 (baseStyle 16) "\n" Nothing]
            [(link.place, link.outline.left, link.outline.width) | link <- linksOf line] @?= [(Rectangle 0 0 90 18, -3, 14)]
        , HUnit.testCase "two texts to edit, one under the other, have dents apart, with all of each in its own" $ do
            fonts <- loadFonts directory
            let shown = scene (\_ sight -> itemsIn sight) Nothing (sized 400 400 (showing (body (List (Editable (Place.place "one\ntwo"), Editable (Place.place "three")))) (space fonts 15)))
                pane = shown.panes Map.! 1
                dents = map slotOutline (slotsIn pane)
            [length [() | (_, line) <- written pane, line.place.top >= dent.top, line.place.top + line.place.height <= dent.top + dent.height] | dent <- dents] @?= [2, 1]
            [other.top - one.top - one.height | (one, other) <- zip dents (drop 1 dents)] @?= [2]
        ]
