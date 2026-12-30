-- | Tests of the hairlines between rows that answer each other.
module GutterSpec (tests) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (TimeOfDay (..))
import Dub.Key (Key (..), Modifier (..))
import GHC.Generics (Generic)
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Layout.Gutter as Gutter
import Hekhal.Internal.Native (Phase (..))
import Hekhal.Internal.Reading (Answer (..), Whole, coveredBy, enterText, press, reading, scene, scrolledBy, showing, sized, wholeOf)
import Hekhal.Internal.Shape (Fonts)
import Hekhal.LogRow (logRow)
import Hekhal.Scene (Frame (..), Ink (..), Item (..), Pane (..), Rectangle (..), Scene (..))
import Hekhal.Widget (Editable (..), List (..), Place, Some (..), Widget, Words (Words))
import Hekhal.Widget qualified as Widget
import Pages
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | What a log's next row is written in.
newtype Draft = Draft {draft :: Text}
    deriving (Eq, Generic)

instance Widget (Place Draft) where
    shown page = Some (Log mempty mempty (Held (Just "a") (logRow "ninshubur" (Just (Clock (TimeOfDay 9 4 0))) (Words "Said.")), thing (logRow "ninshubur" (Just (Clock (TimeOfDay 9 5 0))) (Editable page.draft))))

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Gutter"
        [ HUnit.testCase "lines that pass each other are in lanes, the inner one nearest to the names" $
            linksOf [("a", Nothing), ("b", Nothing), ("c", Just "b"), ("d", Just "a"), ("e", Just "d")] @?= [Link (Just 1) 2 0, Link (Just 0) 3 1, Link (Just 3) 4 0]
        , HUnit.testCase "a line to what isn't there goes out of the page" $
            linksOf [("a", Just "gone"), ("b", Just "a")] @?= [Link Nothing 0 0, Link (Just 0) 1 0]
        , HUnit.testCase "a line goes from the name of a row to that of the one it answers, in a wide window and a narrow one" $ do
            let between now = [(place.top, place.height) | place <- standing now]
            map (length . between) [shown 1900, shown 640] @?= [1, 1]
            -- with a turn to each name
            map (length . lines') [shown 1900, shown 640] @?= [3, 3]
        , HUnit.testCase "messages answer each other in a log that has more than them, as a row to type in" $ do
            let messages = [Held (Just name) (logRow (Words name) Nothing (Words "Said.")) | name <- ["first", "last"]]
            length (standing (showing (fixed (Log (Map.fromList [("last", "first")]) mempty (messages, Words "To type in."))) (sized 1900 600 (reading fonts 15)))) @?= 1
        , HUnit.testCase "there is one to the row right above too" $ do
            let high = [sum (map (.height) (standing (showing (rows 0) (sized width 600 (reading fonts 15))))) | width <- [640, 1900]]
            HUnit.assertBool (show high) (all (> 10) high)
        , HUnit.testCase "in a lane, the line to a row doesn't touch the one from it" $ do
            let spans = [(place.top, place.top + place.height) | place <- standing (showing (log' [("b", "a"), ("c", "b")] ["a", "b", "c"]) (sized 1900 600 (reading fonts 15)))]
            HUnit.assertBool (show spans) (length spans == 2 && maximum (map fst spans) - minimum (map snd spans) > 4)
        , HUnit.testCase "it goes on out of sight, and past what is between" $ do
            let away = scene (scrolledBy 10 10 120 (long 1900))
            [round (place.top - pane.frame.scrolled) | pane <- Map.elems away.panes, Fill place _ <- Map.elems pane.items, place.width <= 1] @?= [0 :: Int]
        , HUnit.testCase "under what is over the page it goes on to the top of the window" $ do
            let away = scene (scrolledBy 10 100 120 (coveredBy 30 (long 1900)))
            [round place.top | Just pane <- [Map.lookup 0 away.panes], Fill place _ <- Map.elems pane.items, place.width <= 1] @?= [0 :: Int]
            length (standing (scrolledBy 10 10 (-10000) (long 1900))) @?= 1
        , HUnit.testCase "up from the row to type in, the cursor is on the text of messages, never on their names or times" $ do
            let now = enterText (showing (wholeOf (Draft "")) (sized 1900 600 (reading fonts 15)))
                out = foldl' (\before (key, modifiers) -> fst (press (const Nothing) Press key modifiers before)) now
                copied pressed = case snd (press (const Nothing) Press (KChar 'c') [] (out ((KEsc, []) : pressed))) of
                    Copied text -> text
                    _ -> ""
                outwards = (KChar 'j', [MCtrl])
                plain = map (\key -> (KChar key, []))
            map copied [plain "k", outwards : plain "k", outwards : plain "gg", plain "gg", [outwards, outwards] <> plain "k" <> [(KChar 'k', [MCtrl])]] @?= ["S", "Said.", "Said.", "S", "Said."]
        , HUnit.testCase "gd goes to what a message answers" $ do
            let after typed = foldl' (\now key -> fst (press (const Nothing) Press (KChar key) [] now)) (shown 1900) (typed :: String)
                glass now = [place.top | pane <- Map.elems (scene now).panes, Glass (place : _) <- Map.elems pane.items]
            glass (after "Ggd") @?= glass (after "gg")
        ]
  where
    rows count = log' [("last", "first")] (["first"] <> replicate count "between" <> ["last"])
    log' :: [(Text, Text)] -> [Text] -> Whole
    log' answers names = fixed (Log (Map.fromList answers) mempty [Held (Just name) (logRow (Words name) Nothing (Words "Said.")) | name <- names])
    shown width = showing (rows 2) (sized width 600 (reading fonts 15))
    long width = scrolledBy 10 10 (-10000) (showing (rows 60) (sized width 300 (reading fonts 15)))
    lines' now = [place | pane <- Map.elems (scene now).panes, Fill place ink <- Map.elems pane.items, ink `elem` [Muted, Foreground]]
    standing now = [place | place <- lines' now, place.width <= 1]
