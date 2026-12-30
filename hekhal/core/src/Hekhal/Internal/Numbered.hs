-- | Things in an order, each found by a number of its own that says nothing about where it is.
module Hekhal.Internal.Numbered (
    Numbered,
    numbered,
    inOrder,
    placed,
    around,
    final,
    onFinal,
) where

import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

data Numbered a = Numbered (Seq (Int, a)) (IntMap Int)

numbered :: [(Int, a)] -> Numbered a
numbered things = Numbered (Seq.fromList things) (IntMap.fromList (zip (map fst things) [0 ..]))

inOrder :: Numbered a -> [(Int, a)]
inOrder (Numbered things _) = toList things

-- | The place of a thing in the order, and the thing.
placed :: Int -> Numbered a -> Maybe (Int, a)
placed number (Numbered things places) = do
    place <- IntMap.lookup number places
    (_, thing) <- Seq.lookup place things
    pure (place, thing)

-- | A thing with those before it, the nearest first, and those after it.
around :: Int -> Numbered a -> Maybe ([(Int, a)], a, [(Int, a)])
around number whole@(Numbered things _) = do
    (place, thing) <- placed number whole
    let (before, after) = Seq.splitAt place things
    pure (foldl (flip (:)) [] before, thing, toList (Seq.drop 1 after))

final :: Numbered a -> Maybe (Int, a)
final (Numbered things _) = Seq.lookup (Seq.length things - 1) things

-- | With another for the last one, or without it.
onFinal :: (a -> Maybe a) -> Numbered a -> Numbered a
onFinal change whole@(Numbered things places) = case final whole of
    Nothing -> whole
    Just (number, thing) -> let others = Seq.take (Seq.length things - 1) things in maybe (Numbered others (IntMap.delete number places)) (\new -> Numbered (others Seq.|> (number, new)) places) (change thing)
