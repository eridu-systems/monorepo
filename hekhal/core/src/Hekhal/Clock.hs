-- | A time of day in hours and minutes. One under another in a window, their colons are in line.
module Hekhal.Clock (
    Clock (..),
    withMinutes,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (STM, atomically, newTVarIO, readTVar, writeTVar)
import Control.Monad (forever)
import Data.Aeson (FromJSON, ToJSON)
import Data.Time (TimeOfDay (..), getZonedTime, localTimeOfDay, zonedTimeToLocalTime)
import Hekhal.Internal.Body (Body (..), Leaf (..), Widget (..))

newtype Clock = Clock TimeOfDay
    deriving newtype (Eq, Show, ToJSON, FromJSON)

instance Widget Clock where
    body (Clock time) = Leaf (Time time)

-- | Runs an action with the time of day, which changes when a minute begins.
withMinutes :: (STM Clock -> IO result) -> IO result
withMinutes action = do
    minute <- timeOfDay >>= newTVarIO . begun
    let go = do
            now <- timeOfDay
            atomically (writeTVar minute (begun now))
            threadDelay (ceiling ((60 - todSec now) * 1_000_000))
    withAsync (forever go) (const (action (Clock <$> readTVar minute)))
  where
    timeOfDay = localTimeOfDay . zonedTimeToLocalTime <$> getZonedTime
    begun now = now{todSec = 0}
