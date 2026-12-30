-- | Tests of rows, whose parts have shares of their width.
module RowSpec (tests) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Layout.Document (columnGap)
import Hekhal.Internal.Layout.Space (overhang)
import Hekhal.Internal.Reading (reading, scene, showing, sized)
import Hekhal.Internal.Shape (Fonts)
import Hekhal.LogRow (logRow, shortened)
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), written)
import Hekhal.Widget (Row (..), Share (..), Some (..), Words (Words), markdown)
import Pages
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Row"
        [ HUnit.testCase "names end in line, and what is said begins in line" $ do
            let lines' = shown 700 [message "lusab" "One." 9 5, message "ninshubur" "Two." 15 11]
            near [right (placeOf "lusab" lines'), right (placeOf "ninshubur" lines')]
            near [left (placeOf "One." lines'), left (placeOf "Two." lines')]
            HUnit.assertBool "the name is before it" (left (placeOf "One." lines') > left (placeOf "lusab" lines'))
        , HUnit.testCase "each part has its share of the width, less the gaps" $ do
            let lefts = map (\(place, _) -> place.left) (shown 802 [Some (Row (markdown "one", Share 3 (markdown "two"), Share 4 (markdown "three")))])
                part = (800 - 2 * columnGap 15) / 8
            HUnit.assertBool (show lefts) (and (zipWith (\at expected -> abs (at - expected - 1) < 1.1) lefts [0, part + columnGap 15, 4 * part + 2 * columnGap 15]) && length lefts == 3)
        , HUnit.testCase "text stays in its part, whatever the width" $
            [ (width, over)
            | width <- [900 .. 926]
            , pane <- panesOf width [Some (Row (Share 10 [message "lusab" long 9 5], Share 10 [message "lusab" long 9 5], Share 5 (markdown "")))]
            , (_, Line{place}) <- written pane
            , let over = right place + overhang - pane.frame.place.width
            , over > 0.001
            ]
                @?= []
        , HUnit.testCase "in a window as narrow as they get, a name of eleven letters is on one line" $
            length [() | (_, runs) <- shown 640 [message "ninshubitti" "One." 9 5], foldMap (.text) runs `elem` ["ninshubitti", "ninshubitti\n"]] @?= 1
        , HUnit.testCase "a name that is wider than its share is cut, in one row" $
            [text | (_, runs) <- shown 420 [message "ninshubitti" "One." 9 5], let text = Text.strip (foldMap (.text) runs), "ni" `Text.isPrefixOf` text || "ti" `Text.isSuffixOf` text] @?= ["ninsh…"]
        , HUnit.testCase "a long name is cut" $
            map shortened ["ninshubur", "barley 29 on plain (lusab)", "ninshubur'sotherself"] @?= ["ninshubur", "barley 29…", "ninshubur's…"]
        , HUnit.testCase "the colons of times are in line, whatever their digits" $
            near [colon | line <- shown 700 [message "a" "One." 11 11, message "b" "Two." 20 48, message "c" "Three." 14 0], Just colon <- [colonOf line]]
        , HUnit.testCase "a row of several shares keeps its columns" $ do
            let lines' = shown 200 [Some (Row [markdown "left", markdown long])]
            top (placeOf "left" lines') @?= top (placeOf "Every" lines')
        ]
  where
    long = Text.replicate 8 "Every row is set as a whole. "
    message name text hour minute = logRow (Words name) (Just (Clock (TimeOfDay hour minute 0))) (markdown text)
    shown :: Double -> [Some] -> [(Rectangle, [Run])]
    shown width rows = [(place, runs) | pane <- panesOf width [Some rows], (_, Line{place, runs}) <- written pane]
    panesOf :: Double -> [Some] -> [Pane]
    panesOf width pages = concat [Map.elems (scene (showing (fixed page) (sized width 600 (reading fonts 15)))).panes | page <- pages]
    placeOf :: Text -> [(Rectangle, [Run])] -> Rectangle
    placeOf start lines' = case [place | (place, runs) <- lines', start `Text.isPrefixOf` foldMap (.text) runs] of
        place : _ -> place
        [] -> error (Text.unpack start <> " isn't shown")
    right, left, top :: Rectangle -> Double
    right place = place.left + place.width
    left place = place.left
    top place = place.top
    colonOf (_, runs) = case [run.left | run <- runs, run.text == ":"] of
        at : _ -> Just at
        [] -> Nothing
    near places = HUnit.assertBool (show places) (length places > 1 && maximum places - minimum places < 1.1)
