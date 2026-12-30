-- | What of a long past a request shows: the cut through the tree of folds that costs the least, where what it forgets has a price, and so has what it shows, and what the model's cache doesn't have yet.
module Merkavah.Memory.Cut (Stretch (..), Node (..), stretches, size, begins, Prices (..), prices, cut, fitting) where

import Data.Foldable (toList)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Data.Traversable (mapAccumR)

-- | Events that are shown raw together or not at all, by where they start in the ledger, and their tokens as a rewritten projection has them: without the thinking.
data Stretch = Stretch {start :: Int, tokens :: Int}
    deriving (Eq, Ord, Show)

-- | A tree of folds over stretches, oldest first. A fold has a higher level than its children.
data Node name stretch
    = Raw stretch
    | Fold {name :: name, level :: Int, tokens :: Int, children :: NonEmpty (Node name stretch)}
    deriving (Eq, Show, Functor, Foldable, Traversable)

stretches :: [Node name stretch] -> [stretch]
stretches = concatMap toList

-- | The tokens of the node as it is shown.
size :: Node name Stretch -> Int
size = \case
    Raw stretch -> stretch.tokens
    Fold{tokens} -> tokens

-- | Where the node's first stretch starts.
begins :: Node name Stretch -> Int
begins = \case
    Raw stretch -> stretch.start
    Fold{children} -> begins (NonEmpty.head children)

-- | In tokens of input. What is forgotten is counted in bits: a fold of an eighth of its stretches' tokens has lost three of each token, which count the less the older they are.
data Prices = Prices
    { forgetting :: Double
    -- ^ A bit of the newest stretch.
    , showing :: Double
    -- ^ A token, in all the requests until the cut is likely to be another.
    , writing :: Double
    -- ^ A token that the cache doesn't have.
    , changing :: Double
    -- ^ Any change, which also loses the model its latest thoughts.
    }

-- | Fitted to an agent's requests: against a context that is made anew when it is full, it forgets as much at two thirds of the cost.
prices :: Prices
prices = Prices{forgetting = 1.8, showing = 1, writing = 1.9, changing = 10_000}

-- | Given how many of the newest tokens have to be raw, the past, and the nodes that the last request showed, each with its tokens there: how many of these stay, and the nodes after them, up to the present. The past has all the stretches of what was shown, and may have newer ones.
cut :: Prices -> Int -> [Node name Stretch] -> [(Node name Stretch, Int)] -> (Int, [Node name Stretch])
cut price recent past shown = (kept, following)
  where
    (_, (kept, following)) = List.minimumBy (\(one, _) (other, _) -> compare one other) (staying : changes)
    changes = [(cost + Sum price.changing, after') | (cost, after') <- take (length shown) options]
    staying = last options
    -- for each of the shown, and for the present, what it costs to keep all before it and choose the rest
    options = zipWith option [0 ..] (scanl (\(before, _) (node, tokens) -> (before + price.forgetting * lost node + price.showing * fromIntegral tokens, Just node)) (0, Nothing) shown)
    option count (before, end) =
        let (cost, nodes) = after end priced in (Sum before <> cost, (count, nodes))
    after = \case
        Nothing -> foldMap (.best)
        Just end -> foldMap (since (List.foldl' (\_ stretch -> stretch.start) 0 (toList end)))
    since end node
        | node.end <= end = mempty
        | node.begin > end = node.best
        | otherwise = foldMap (since end) node.under
    priced = map pricedAs past
    pricedAs node = Priced{begin = begins node, end = List.foldl' (\_ stretch -> stretch.start) 0 (toList node), best, under}
      where
        under = case node of
            Raw _ -> []
            Fold{children} -> map pricedAs (toList children)
        itself = (Sum (price.forgetting * lost node + (price.showing + price.writing) * fromIntegral (size node)), [node])
        best
            | null under = itself
            | any ((>= recentFrom) . (.start)) node || fst opened < fst itself = opened
            | otherwise = itself
        opened = foldMap (.best) under
    recentFrom = snd (List.foldl' (\(newer, oldest) stretch -> (newer + stretch.tokens, if newer < recent then stretch.start else oldest)) (0, maxBound) (reverse (stretches past)))
    lost node = case node of
        Raw _ -> 0
        Fold{} ->
            let whole = sum ((.tokens) <$> toList node)
             in max 0 (logBase 2 (fromIntegral (max 1 whole) / fromIntegral (max 1 (size node)))) * sum [Map.findWithDefault 0 stretch.start detail | stretch <- toList node]
    -- A stretch's detail is worth its tokens times its age, in stretches from the newest, to the minus 0.7.
    detail = Map.fromList (snd (mapAccumR (\age stretch -> (age + 1, (stretch.start, fromIntegral stretch.tokens * age ** (-0.7 :: Double)))) 1 (stretches past)))

-- | The nodes that show all of the past anew, in so many tokens if folds can do it: what is shown gets dearer until it fits.
fitting :: Int -> Prices -> Int -> [Node name Stretch] -> [Node name Stretch]
fitting room price recent past = fromMaybe (last attempts) (List.find ((<= room) . sum . map size) attempts)
  where
    attempts = [snd (cut price{showing} recent past []) | showing <- take 40 (iterate (* 1.5) price.showing)]

-- | A node from its first stretch to its last, with what of it costs the least where nothing of it is in the cache.
data Priced name = Priced {begin, end :: Int, best :: (Sum Double, [Node name Stretch]), under :: [Priced name]}
