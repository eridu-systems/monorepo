-- | Tests of how what a page says that is new gets onto it.
module InkSpec (tests) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Dub.Key (Key (..))
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Ink
import Hekhal.Internal.Native (Leaf (..), Phase (..), Plane (..))
import Hekhal.Internal.Place qualified as Place
import Hekhal.Internal.Reading hiding (scene)
import Hekhal.Internal.Reading qualified as Reading
import Hekhal.Internal.Shape (Fonts)
import Hekhal.LogRow (logRow)
import Hekhal.Scene (Caret (..), Frame (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), inWindow, written)
import Hekhal.Widget (Editable (..), List (Log), Words (..))
import Pages (fixed)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Ink"
        [ HUnit.testCase "what a page shows first is print, and so is what one scrolls to, and another page" $ do
            let before = page talk
                more = showing (view (talk <> ["and more"])) before
                first = said 1 0 before
            resting first @?= True
            map (\(number, count) -> resting (told number count more first)) [(1, 0), (2, 1), (1, 1)] @?= [True, True, False]
            resting (told 1 1 (showing (view ["quite", "another"]) before) first) @?= True
        , HUnit.testCase "a new line has the page slide up from where it was, and is written of nothing, while the last row stays" $ do
            let before = page (talk <> ["row"])
                after = showing (view (talk <> ["new words", "row"])) before
                now = told 1 1 after (said 1 0 before)
                at text = maybe 0 (`offsetOf` itemOf text after) (sheetOf now 1)
                high = placeOf "line 40" after - placeOf "line 39" after
            map (\text -> round (at text / high)) ["line 30", "line 40", "row"] @?= [1, 1, 0 :: Int]
            turned 1 now @?= [([], ["new words"])]
            isOver now @?= True
            -- it comes out from behind the row
            let room later = [round ((to - from) / high * 100) :: Int | Just sheet <- [sheetOf later 1], Just pane <- [Map.lookup 1 (Reading.scene after).panes], (from, to) <- maybe [] (map (roomOf sheet pane) . (.rooms)) sheet.turn]
            (room now, room (iterate (advanced 0.01) now !! 60)) @?= ([0], [100])
        , HUnit.testCase "what changes beside a name is seen between the rows above and below" $ do
            let rows texts = fixed (Log mempty mempty (zipWith (\name text -> logRow (Words name) (Just (Clock (TimeOfDay 9 0 0))) (Words text)) ["ann", "bob", "cyd"] texts))
                before = showing (rows ["one", "two", "three"]) (sized 400 300 (reading fonts 14))
                after = showing (rows ["one", "two more", "three"]) before
                (above, line, below) = (snd (found "one" after), snd (found "two more" after), snd (found "three" after))
                rooms' = [roomOf sheet pane room | Just sheet <- [sheetOf (told 1 1 after (said 1 0 before)) 1], Just pane <- [Map.lookup 1 (Reading.scene after).panes], room <- maybe [] (.rooms) sheet.turn]
            [(from >= above.place.top + above.place.height, from <= line.place.top, line.place.top + line.place.height <= to, to <= below.place.top) | (from, to) <- rooms'] @?= [(True, True, True, True)]
        , HUnit.testCase "one who has scrolled up sees nothing move" $ do
            let writing texts = fixed (Log mempty mempty (map Words texts, Editable (Place.place "a draft")))
                before = keys "gg" (showing (writing talk) (sized 400 300 (reading fonts 14)))
                after = showing (writing (talk <> ["new words"])) before
                now = told 1 1 after (said 1 0 before)
            map (null . sheetOf now) [1, 2] @?= [True, True]
        , HUnit.testCase "what is sent goes up onto the log from where it was written, unless that is scrolled away from its end" $ do
            let writing texts draft = fixed (Log mempty mempty (map Words texts, Editable (Place.place draft)))
                before = showing (writing talk "a few words") (sized 400 300 (reading fonts 14))
                sent = told 1 1 . showing (writing (talk <> ["a few words"]) "")
                now = sent before (said 1 0 before)
                scrolled = keys "gg" before
                slot = [inWindow pane line.place | Just pane <- [Map.lookup 2 (Reading.scene before).panes], (_, line) <- written pane]
                from = [inWindow pane{frame = pane.frame{scrolled = pane.frame.scrolled - down}} line.place | Just pane <- [Map.lookup 1 (Reading.scene (showing (writing (talk <> ["a few words"]) "") before)).panes], Was{down, line} <- foldMap (.was) (sheetOf now 1 >>= (.turn))]
            (turned 1 now, turned 2 now) @?= ([(["a few words"], ["a few words"])], [])
            map (.top) from @?= map (.top) slot
            isOver now @?= True
            map (null . sheetOf (sent scrolled (said 1 0 scrolled))) [1, 2] @?= [True, True]
        , HUnit.testCase "a line that is changed is made of what it was, and nothing else moves" $ do
            let before = page (talk <> ["it said its name", "row"])
                after = showing (view (talk <> ["it said their name", "row"])) before
                now = told 1 1 after (said 1 0 before)
            turned 1 now @?= [(["it said its name"], ["it said their name"])]
            maybe 0 (`offsetOf` itemOf "row" after) (sheetOf now 1) @?= 0
            isOver now @?= True
        , HUnit.testCase "one that is changed again is made of its ink as it is by then" $ do
            let before = page (talk <> ["a name", "row"])
                during = showing (view (talk <> ["a much longer name", "row"])) before
                now = told 1 2 (showing (view (talk <> ["a name", "row"])) during) (iterate (advanced 0.01) (told 1 1 during (said 1 0 before)) !! 15)
            turned 1 now @?= [([], ["a name"])]
            (Map.lookup (itemOf "a much longer name" during) . (.parts) =<< (.turn) =<< sheetOf now 1) @?= Just (Just 0, 0)
        , HUnit.testCase "what is typed is dry at once, and what is said meanwhile isn't" $ do
            let before = page (talk <> ["it was", "and", "row"])
                typed' = showing (view (talk <> ["it was", "and", "rows"])) before
                both = showing (view (talk <> ["it was said", "and", "rows"])) before
                typing now = aimed 1 (Just (Caret 1 (itemOf "rows" now) 4)) (Leaf 1 (Map.fromList [(1, 1), (2, 1)]) True (Plane "" Map.empty)) (Reading.scene now) (said 1 0 before)
                isDryIn seconds now = resting (iterate (advanced 0.01) now !! round (100 * seconds :: Double))
            map (isDryIn 0.7) [typing typed', told 1 1 typed' (said 1 0 before), typing both] @?= [True, False, False]
            ((.typed) =<< (.turn) =<< sheetOf (typing both) 1) @?= Just 1
        , HUnit.testCase "in a narrower window all of a text is made of all of it" $ do
            let before = page ["one two three four five six seven eight nine ten eleven twelve", "row"]
                after = sized 200 300 before
                now = told 1 0 after (said 1 0 before)
                (olds, news) = unzip (turned 1 now)
            length (linesIn after) > length (linesIn before) @?= True
            length olds @?= 1
            map (Text.unwords . concat) [olds, news] @?= replicate 2 "one two three four five six seven eight nine ten eleven twelve"
            isOver now @?= True
        , HUnit.testCase "more than fits the window comes up as ink, too, and is dry in six seconds" $ do
            let before = page (talk <> ["row"])
                now = told 1 1 (showing (view (talk <> replicate 12 (Text.unwords (replicate 20 "word")) <> ["row"])) before) (said 1 0 before)
            resting now @?= False
            isOver now @?= True
        ]
  where
    talk = ["line " <> Text.show number | number <- [1 .. 40 :: Int]]
    view = fixed . Log mempty mempty . map Words
    page texts = keys "G" (showing (view texts) (sized 400 300 (reading fonts 14)))
    keys :: String -> Reading -> Reading
    keys those now = foldl' (\before key -> fst (press (const Nothing) Press (KChar key) [] before)) now those
    told number count now = aimed 1 Nothing (Leaf number (Map.fromList [(1, count), (2, count)]) True (Plane "" Map.empty)) (Reading.scene now)
    said number count now = told number count now none
    linesIn = maybe [] written . Map.lookup 1 . (.panes) . Reading.scene
    textOf line = Text.strip (Text.concat (map (.text) line.runs))
    found :: Text -> Reading -> (Int, Item)
    found text now = head' [one | one@(_, line) <- linesIn now, textOf line == text]
    itemOf text now = fst (found text now)
    placeOf text now = (snd (found text now)).baseline
    isOver now = resting (iterate (advanced 0.03) now !! 200)
    -- what each part of what changed was that isn't ink yet, and what it becomes
    turned :: Int -> Ink -> [([Text], [Text])]
    turned pane now = Map.elems (Map.unionWith (<>) (Map.fromListWith (flip (<>)) [(part, ([textOf line], [])) | Was{part, line} <- foldMap (.was) turn']) (Map.fromListWith (flip (<>)) [(part, ([], [textOf line])) | Becomes{part = Just part, line} <- foldMap (.becomes) turn']))
      where
        turn' = sheetOf now pane >>= (.turn)
    head' = \case one : _ -> one; [] -> error "there is none"
