-- | Remembering what a function of a number gave, as a lazy table: each answer is worked out the first time it is asked for, and the table is as old as whatever holds it, so nothing outlives its use.
module Hekhal.Internal.Memo (
    Table,
    tabulate,
    at,
) where

-- | A binary trie over the numbers from 0, each place a thunk: the left branch has the odd numbers and the right the even ones.
data Table a = Table a (Table a) (Table a)

-- | The function's values as a table that computes each when it is first looked up.
tabulate :: (Int -> a) -> Table a
tabulate f = go 0 1
  where
    go base step = Table (f base) (go (base + step) (step * 2)) (go (base + 2 * step) (step * 2))

-- | The answer for a number; for a negative one, that for 0.
at :: Table a -> Int -> a
at (Table here odds evens) n
    | n <= 0 = here
    | odd n = at odds ((n - 1) `div` 2)
    | otherwise = at evens ((n - 2) `div` 2)
