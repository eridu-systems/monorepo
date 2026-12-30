-- | When something happened, as the clock on the wall there had it.
module Merkavah.Moment (Moment (..), now, instant, shown, exactly, fromExactly, since, sleep, sleepUntil) where

import Codec.Serialise (Serialise)
import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON)
import Data.Function (on)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, ZonedTime, addUTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime, getZonedTime, parseTimeM, zonedTimeToUTC)
import Merkavah.AsJSON (AsJSON (..))

-- | A time with its offset from UTC, which its JSON has too. Two are the same if they are the same instant.
newtype Moment = Moment ZonedTime
    deriving newtype (Show, ToJSON, FromJSON)
    deriving (Serialise) via AsJSON Moment

instance Eq Moment where
    (==) = (==) `on` instant

instance Ord Moment where
    compare = compare `on` instant

now :: IO Moment
now = Moment <$> getZonedTime

instant :: Moment -> UTCTime
instant (Moment time) = zonedTimeToUTC time

-- | As events show it, to the minute: @2026-12-24 15:24@. The ledger has it exactly.
shown :: Moment -> Text
shown (Moment time) = Text.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" time)

-- | With its fraction of a second and its offset from UTC, which 'fromExactly' reads.
exactly :: Moment -> Text
exactly (Moment time) = Text.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%z" time)

fromExactly :: Text -> Maybe Moment
fromExactly = fmap Moment . parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%z" . Text.unpack

-- | How long ago it was.
since :: Moment -> IO NominalDiffTime
since moment = (`diffUTCTime` instant moment) <$> getCurrentTime

-- | 'sleepUntil' so long from now.
sleep :: NominalDiffTime -> IO ()
sleep time = getCurrentTime >>= sleepUntil . addUTCTime time

-- | Waits for the time by the clock, which goes on while the machine sleeps.
sleepUntil :: UTCTime -> IO ()
sleepUntil time = do
    left <- (time `diffUTCTime`) <$> getCurrentTime
    when (left > 0) (threadDelay (ceiling (1_000_000 * min 60 left)) >> sleepUntil time)
