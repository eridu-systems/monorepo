-- | Where a video moves.
module Merkavah.Movement (whereItMoves) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString

-- | Which of the frames, given small and grey, to show so that about as much moves from each to the next: at most so many, always with the first and the last. All of them where they fit and each differs.
whereItMoves :: Int -> [ByteString] -> [Int]
whereItMoves most frames
    | null frames || most < 1 = []
    | most == 1 || length frames == 1 = [0]
    | otherwise = narrowed (40 :: Int) 0 (sum moved)
  where
    final = length frames - 1
    moved = movement frames
    -- the smallest step with which they are few enough
    narrowed tries low high
        | few low = picked low
        | tries == 0 = picked high
        | few middle = narrowed (tries - 1) low middle
        | otherwise = narrowed (tries - 1) middle high
      where
        middle = (low + high) / 2
    few step = length (picked step) <= most
    picked step = 0 : go 0 (zip [1 ..] moved)
      where
        go _ [] = [final]
        go sofar ((index, more) : rest)
            | index == final = [final]
            | sofar + more > step = index : go 0 rest
            | otherwise = go (sofar + more) rest

-- | How much moves up to each frame after the first, as the share of the picture that changes. It is told from the last frame that counted as different, so that a slow fade adds up and noise doesn't.
movement :: [ByteString] -> [Double]
movement [] = []
movement (first : later) = go first later
  where
    go _ [] = []
    go before (frame : rest)
        | changed == 0 = 0 : go before rest
        | otherwise = fromIntegral changed / fromIntegral (max 1 (ByteString.length frame)) : go frame rest
      where
        changed = foldl' (\count (one, other) -> if abs (fromIntegral one - fromIntegral other :: Int) > 6 then count + 1 else count) (0 :: Int) (ByteString.zip before frame)
