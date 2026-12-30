-- | Which folds and stretches of a long past are shown, on random trees.
module CutSpec (tests) where

import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Merkavah.Memory.Cut
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
    testGroup
        "the cut"
        [ testProperty "every stretch is shown once, in order, whatever was shown before" $ forAll trees \past (NonNegative recent) -> forAll (shownOf past) \shown ->
            let (kept, following) = cut cheap recent past shown
             in stretches (map fst (take kept shown) <> following) === stretches past
        , testProperty "the newest stretches are raw where the request is new" $ forAll trees \past (NonNegative recent) ->
            let raw = reverse [stretch | Raw stretch <- snd (cut cheap recent past [])]
                newest = [stretch | (after, stretch) <- zip (scanl (+) 0 ((.tokens) <$> reverse (stretches past))) (reverse (stretches past)), after < recent]
             in take (length newest) raw === newest
        , testProperty "where a change costs much, all that was shown stays" $ forAll trees \past -> forAll (shownOf past) \shown ->
            fst (cut cheap{changing = 1e9} 0 past shown) === length shown
        , testCase "it folds the older of two alike, and what is shown before that stays" do
            cut Prices{forgetting = 0.5, showing = 1, writing = 0.01, changing = 0} 0 [pair 0, pair 2, pair 4] ((pair 0, 10) : [(Raw (Stretch start 50), 50) | start <- [2 .. 5]]) @?= (1, [pair 2, Raw (Stretch 4 50), Raw (Stretch 5 50)])
        , testProperty "anew, it takes more than the room only if the fewest nodes do" $ forAll trees \past (NonNegative room) ->
            let taken = sum . map size
             in taken (fitting room cheap 0 past) <= max room (sum (map size (snd (cut cheap{forgetting = 0} 0 past []))))
        , testCase "where forgetting costs much, all is raw" do
            cut cheap{forgetting = 1e6} 0 [pair 0, pair 2] [] @?= (0, [Raw (Stretch start 50) | start <- [0 .. 3]])
        ]
  where
    pair start = Fold{name = (), level = 1, tokens = 10, children = Raw (Stretch start 50) :| [Raw (Stretch (start + 1) 50)]}
    cheap = Prices{forgetting = 1, showing = 1, writing = 1, changing = 5}

trees :: Gen [Node () Stretch]
trees = snd . List.mapAccumL number 0 <$> resize 8 (listOf (tree (3 :: Int)))
  where
    number at node = List.mapAccumL (\start tokens -> (start + 1, Stretch{start, tokens})) at node
    tree depth = frequency ([(1, Raw <$> choose (1, 60))] <> [(2, Fold () depth <$> choose (1, 40) <*> ((:|) <$> tree (depth - 1) <*> resize 3 (listOf (tree (depth - 1))))) | depth > 0])

-- | What a request may have shown of the past, up to some point.
shownOf :: [Node () Stretch] -> Gen [(Node () Stretch, Int)]
shownOf past = do
    nodes <- concat <$> traverse opened past
    count <- choose (0, length nodes)
    pure [(node, size node) | node <- take count nodes]
  where
    opened node = case node of
        Raw _ -> pure [node]
        Fold{children} -> oneof [pure [node], foldMap id <$> traverse opened children]
