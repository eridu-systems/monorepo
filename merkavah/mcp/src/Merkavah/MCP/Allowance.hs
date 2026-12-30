-- | How much a server may bring into the ledger and the context: a store that fills at an even rate up to its capacity, so that a server that floods costs no more over any time than the capacity and what came in during it.
module Merkavah.MCP.Allowance (Allowance, Rate (..), newAllowance, spend, spendLater) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Monad (unless)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Merkavah.Moment (sleep)

data Rate = Rate {capacity, perMinute :: Double}

data Allowance = Allowance {rate :: Rate, level :: MVar (Double, UTCTime)}

newAllowance :: Rate -> IO Allowance
newAllowance rate = getCurrentTime >>= fmap (Allowance rate) . newMVar . (rate.capacity,)

-- | Takes as much, if it is there, and says whether it was.
spend :: Allowance -> Double -> IO Bool
spend allowance cost = modifyMVar allowance.level \(before, since) -> do
    now <- getCurrentTime
    let level = min allowance.rate.capacity (before + allowance.rate.perMinute * realToFrac (now `diffUTCTime` since) / 60)
    pure if cost <= level then ((level - cost, now), True) else ((level, now), False)

-- | Takes as much once it is there. What costs more than there can ever be takes all.
spendLater :: Allowance -> Double -> IO ()
spendLater allowance cost = do
    done <- spend allowance (min cost allowance.rate.capacity)
    unless done (sleep 1 >> spendLater allowance cost)
