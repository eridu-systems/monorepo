-- | Tests of how glass moves.
module SloshSpec (tests) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Hekhal.Internal.Dent (glassIn)
import Hekhal.Internal.Liquid (Part (..))
import Hekhal.Internal.Slosh hiding (aimed)
import Hekhal.Internal.Slosh qualified as Slosh
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Scene (..))
import Test.QuickCheck qualified as QuickCheck
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit
import Test.Tasty.QuickCheck qualified as Tasty.QuickCheck

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Slosh"
        [ HUnit.testCase "glass that wasn't there is there at once" $ do
            let first = aimed (glass "log" [line 0]) still
            (resting first, placesOf first) @?= (True, roomy [line 0])
        , HUnit.testCase "it sets out slowly, its front and its middle ahead, goes a little too far once, and is there" $ do
            let after seconds = advanced none seconds (aimed (glass "log" [Rectangle 10 18 80 18]) (aimed (glass "log" [Rectangle 10 0 80 18]) still))
                lows = map (lowest . after . (/ 400)) [0 .. 200]
                slower = map (lowest . after . (/ 200)) [0 .. 100]
                turns = [index | (index, one, other) <- zip3 [1 :: Int ..] slower (drop 1 slower), other < one - 0.02]
                fronts = map bottomOf (placesOf (after 0.015))
                highest = maximum (map (high . after . (/ 400)) [0 .. 200])
            HUnit.assertBool (show (take 4 lows)) (lows !! 1 < 20.3 && lows !! 3 - lows !! 2 > lows !! 1 - lows !! 0)
            HUnit.assertBool (show fronts) (maximum fronts > fronts !! 0 + 0.5)
            HUnit.assertBool (show highest) (highest > 26)
            HUnit.assertBool (show lows) (maximum lows > 38.03 && maximum lows < 39.5)
            HUnit.assertBool (show turns) (not (null turns) && turns == [minimum turns .. maximum turns])
            placesOf (after 1) @?= [Rectangle 4 16 92 22]
        , HUnit.testCase "it is as wide as it was until it arrives, then as wide as its place, and nowhere jumps" $ do
            let on from to = [advanced none (at / 100) (aimed (glass "log" [Rectangle 0 600 to 18]) (aimed (glass "log" [Rectangle 0 0 from 18]) still)) | at <- [0 .. 70]]
                travelling = takeWhile ((< 590) . lowest)
            for_ [(400, 100), (100, 400)] \(from, to) -> do
                let widths = map wide (on from to)
                HUnit.assertBool (show widths) (all (\now -> abs (wide now - from - 12) < 25) (travelling (on from to)))
                HUnit.assertBool (show widths) (and (zipWith (\one other -> abs (one - other) < 70) widths (drop 1 widths)))
                HUnit.assertBool "it is drawn out too long" (maximum (map high (on from to)) < 110)
        , HUnit.testCase "twice the way takes it about half as long again" $ do
            let taken way = head' [time | time <- map (/ 1000) [1 ..], let now = advanced none time (aimed (glass "log" [Rectangle 0 way 80 18]) (aimed (glass "log" [Rectangle 0 0 80 18]) still)), abs (lowest now - way - 20) < way / 20]
                ratios = [taken (2 * way) / taken way | way <- [100, 200, 400]]
            HUnit.assertBool (show (map taken [18, 100, 200, 400, 800])) (all (\ratio -> ratio > 1.3 && ratio < 1.6) ratios)
        , HUnit.testCase "while a key repeats it doesn't turn back" $ do
            let step now number = advanced none 0.008 (aimed (glass "log" [line (fromIntegral (number `div` 4))]) now)
                lows = map lowest (drop 1 (scanl step still [0 .. 40 :: Int]))
            HUnit.assertBool (show lows) (and (zipWith (\one other -> other > one - 0.01) lows (drop 1 lows)))
        , HUnit.testCase "it doesn't jump when it is sent somewhere, to more lines or to fewer" $ do
            let one = aimed (glass "log" [line 0, line 1, line 2]) still
                other = advanced none 0.03 (aimed (glass "log" [line 5]) one)
                covered now = sum [part.width * part.height | part <- placesOf now]
                same before after = HUnit.assertBool (show (covered before, covered after)) (abs (covered before - covered after) < 0.01)
            same one (aimed (glass "log" [line 5]) one)
            same other (aimed (glass "log" [line 1, line 2, line 3, line 4]) other)
        , HUnit.testCase "what is in one line is one piece, which grows without turning back" $ do
            let cells width = [Rectangle 10 0 20 18, Rectangle 37 0 width 18]
                rightmost now = maximum [part.left + part.width | part <- placesOf now]
                step now number = advanced none 0.02 (aimed (glass "log" (cells (5 + 8 * fromIntegral (number `div` 4)))) now)
                rights = map rightmost (drop 1 (scanl step still [0 .. 24 :: Int]))
            placesOf (aimed (glass "log" (cells 30)) still) @?= [Rectangle 4 (-2) 69 22]
            HUnit.assertBool (show rights) (and (zipWith (\one other -> other > one - 0.01) rights (drop 1 rights)))
        , HUnit.testCase "when a word is added, the rest is drawn a little thinner for a moment" $ do
            let now = advanced none 0.01 (aimed (glass "log" [Rectangle 0 0 80 18]) (aimed (glass "log" [Rectangle 0 0 40 18]) still))
                heights = map (.height) (placesOf now)
            HUnit.assertBool (show heights) (maximum heights < 21.9 && minimum heights > 17)
        , HUnit.testCase "another page's glass has no way to come" $
            resting (aimed (glass "history" [line 5]) (aimed (glass "log" [line 0]) still)) @?= True
        , HUnit.testCase "it flies from pane to pane" $ do
            let both live = Scene (Map.fromList [(number, Pane (Frame name (Rectangle left 0 100 800) 0) (Map.singleton (-1) ((if number == live then Glass else Trace) [line 0]))) | (number, name, left) <- [(1, "log", 0), (2, "queue", 200)]]) Nothing
                flown = aimed (both 2) (aimed (both 1) still)
                from now = minimum (map (.left) (placesOf now))
            (resting flown, flying flown) @?= (False, Set.singleton (2, -1))
            -- as its pane has it, which is 200 to the right of where it was
            from flown @?= -206
            (resting (advanced none 1 flown), flying (advanced none 1 flown), placesOf (advanced none 1 flown)) @?= (True, Set.empty, roomy [line 0])
        , HUnit.testCase "it goes no further into a window that grows than that is, and takes its new width only there" $ do
            let flown = aimed (glass "log" [Rectangle 200 0 300 18]) (aimed (glass "log" [Rectangle 0 0 100 18]) still)
                growing = scanl (\now step -> advanced (const (Just (Rectangle 150 (-20) (min 400 (12 * step)) 60))) 0.02 now) flown [1 .. 50]
                rights = map (\now -> maximum [part.left + part.width | part <- placesOf now]) growing
            HUnit.assertBool (show rights) (and (zipWith (\step right -> right < 150 + 12 * step + 8) [0 .. 24] rights))
            HUnit.assertBool (show (map wide growing)) (all ((< 180) . wide) (take 25 growing))
            placesOf (last growing) @?= roomy [Rectangle 200 0 300 18]
        , Tasty.QuickCheck.testProperty "while a selection gets longer or shorter at one end, the rows of a log at the other end stay as they are" $
            QuickCheck.forAll ((,) <$> QuickCheck.arbitrary <*> QuickCheck.listOf1 ((,) <$> QuickCheck.choose (2, 8) <*> QuickCheck.choose (20, 600))) \(isDown, ends) ->
                let row at = [Rectangle 0 (44 * at) 80 18, Rectangle 100 (44 * at) 40 18, Rectangle 160 (44 * at) 700 18, Rectangle 160 (44 * at + 18) 700 18]
                    -- from the row that stays, down or up to a place in another
                    upTo (count, end)
                        | isDown = concatMap (row . fromIntegral) [0 .. count - 1 :: Int] <> [Rectangle 160 (44 * fromIntegral count) end 18]
                        | otherwise = Rectangle (860 - end) (-44 * fromIntegral count) end 18 : concatMap (row . fromIntegral . negate) [count - 1, count - 2 .. 0 :: Int]
                    start = aimed (glass "log" (upTo (3, 50))) still
                    moments = concat (drop 1 (scanl (\states end -> take 6 (drop 1 (iterate (advanced none 0.01) (aimed (glass "log" (upTo end)) (last (start : states)))))) [] ends))
                    -- a drop is drawn in six pieces from the left to the right
                    dropsOf now = if resting now then placesOf now else pieces (placesOf now)
                    pieces = \case
                        [] -> []
                        those -> let (one, others) = splitAt 6 those in Rectangle (minimum (map (.left) one)) (minimum (map (.top) one)) (sum (map (.width) one)) (maximum (map bottomOf one) - minimum (map (.top) one)) : pieces others
                    off now = [(place, nearest) | place <- roomy (take 4 (row 0)), let nearest = minimum [abs (one.left - place.left) + abs (one.width - place.width) + abs (one.top - place.top) | one <- dropsOf now], nearest > 12]
                 in QuickCheck.counterexample (show (map off (take 6 moments))) (all (null . off) moments)
        , Tasty.QuickCheck.testProperty "while it is sent from place to place it is never in more drops than there were places at once" $
            QuickCheck.forAll (QuickCheck.listOf1 ((,) <$> QuickCheck.choose (0, 30) <*> QuickCheck.choose (0, 30 :: Int))) \ways ->
                let rows (one, other) = map (line . fromIntegral) [min one other .. max one other]
                    piecesOf now = length (placesOf now)
                    most = piecesOf (advanced none 0.001 (aimed (glass "log" [line 0, line 1]) (aimed (glass "log" [line 5, line 6]) still))) `div` 2
                    end = foldl' (\now places -> advanced none 0.03 (aimed (glass "log" (rows places)) now)) still ways
                 in QuickCheck.counterexample (show (piecesOf end)) (piecesOf end <= most * maximum (map (length . rows) ways))
        , Tasty.QuickCheck.testProperty "it comes to rest where it was sent within a second" $
            QuickCheck.forAll (QuickCheck.resize 12 . QuickCheck.listOf1 $ (QuickCheck.listOf1 (line . fromIntegral <$> QuickCheck.choose (0, 40 :: Int)))) \ways ->
                let end = advanced none 1 (foldl' (\now places -> advanced none 0.03 (aimed (glass "log" places) now)) still ways)
                 in QuickCheck.counterexample (show (placesOf end)) (resting end && placesOf end == roomy (last ways))
        ]
  where
    line at = Rectangle 0 (18 * at) 100 18
    none = const Nothing
    head' = \case one : _ -> one; [] -> error "it never is"
    roomy = glassIn (Pane (Frame "" (Rectangle 0 0 100 800) 0) Map.empty)
    glass name places = Scene (Map.singleton 1 (Pane (Frame name (Rectangle 0 0 100 800) 0) (Map.singleton (-1) (Glass places)))) Nothing
    placesOf now = map (.place) (concat (Map.elems (bodies now)))
    bottomOf part = part.top + part.height
    lowest = maximum . map bottomOf . placesOf
    high now = lowest now - minimum (map (.top) (placesOf now))
    wide now = maximum [part.left + part.width | part <- placesOf now] - minimum (map (.left) (placesOf now))

aimed :: Scene -> Slosh -> Slosh
aimed = Slosh.aimed (const False)
