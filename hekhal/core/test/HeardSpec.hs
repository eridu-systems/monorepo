-- | Tests of what a window says, for screen readers and other programs.
module HeardSpec (tests) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Heard
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Reading hiding (press)
import Hekhal.Internal.Shape (Fonts)
import Hekhal.LogRow (logRow)
import Hekhal.Scene (Run (text), Scene (panes))
import Hekhal.Widget (Editable (..), Flow (..), List (..), Some (..), Words (Wet, Words), markdown)
import Hekhal.Widget qualified as Widget
import Pages (fixed)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Heard"
        [ HUnit.testCase "a paragraph says what is in it, and a link that is broken over two lines is one" $
            said 120 (fixed (markdown "See [the list of the brewers](a:1), ask [@Dumuzi](a:5).")) @?= [["(See <a:1 the list of the brewers> , ask <a:5 @Dumuzi> .)"]]
        , HUnit.testCase "a box is called what is said after it, and a button by its words" $
            said 400 (fixed [Some (Flow (Widget.Checkbox (Place.place True), Words "Count the sacks")), Some (Flow [Widget.Button "Shut the door" [], Widget.Button "Leave it" []])])
                @?= [["([x Count the sacks])", "([Shut the door] [Leave it])"]]
        , HUnit.testCase "a button that begins with a box is one, by the rest of its words" $
            said 400 (fixed [Some (Flow [Widget.Button "☑ Another" []]), Some (Flow [Widget.Button "☐ None of them" []])]) @?= [["([x Another])", "([_ None of them])"]]
        , HUnit.testCase "an entry of a log has what it says and who says it, and what goes on now is told from the rest" $
            said 700 (fixed (Log mempty mempty (logRow "Nammu" (Just (Clock (TimeOfDay 17 8 0))) ("count sacks " <> Wet "is running"), Editable (Place.place "one\ntwo"))))
                @?= [["(Nammu 17:08 count sacks ~is running~)"], ["({: one two})"]]
        , HUnit.testCase "a text to edit is all that is said in its field, and not the end of its last line" $
            [foldMap (foldMap (.text) . (.runs)) those | (_, pane, units) <- shownIn 400 (fixed [Some (Editable (Place.place "one\ntwo")), Some (Words "three")]), Field _ those <- concatMap inside (heardIn units pane)] @?= ["one\ntwo"]
        ]
  where
    inside = \case
        Paragraph those -> toList those
        one -> [one]
    shownIn width page = let now = sized width 300 (showing page (reading fonts 14)) in [(number, pane, Map.findWithDefault [] number (unitsIn now)) | (number, pane) <- Map.toList (scene now).panes]
    said width page = [map spelled (heardIn units pane) | (_, pane, units) <- shownIn width page]

spelled :: Heard -> Text
spelled = \case
    Entry inside -> "entry " <> Text.unwords (spelled <$> toList inside)
    Paragraph inside -> "(" <> Text.unwords (spelled <$> toList inside) <> ")"
    Said isWet those -> if isWet then "~" <> saying those <> "~" else saying those
    Control (Link address) name _ -> "<" <> address <> " " <> name <> ">"
    Control Button name _ -> "[" <> name <> "]"
    Control (Checkbox isOn) name _ -> "[" <> (if isOn then "x" else "_") <> " " <> name <> "]"
    Field name those -> "{" <> name <> ": " <> saying those <> "}"
