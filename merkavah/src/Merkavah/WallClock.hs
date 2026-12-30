-- | When the clock on the wall shows a time, in a zone whose offset changes: it is asked for with the offset that the zone has at an instant, as 'Data.Time.getTimeZone' gives it.
module Merkavah.WallClock (nextAt) where

import Data.Time (Day, LocalTime (..), TimeOfDay, TimeZone, UTCTime, addUTCTime, localTimeToUTC, nominalDay, utc, utcToLocalTime)

-- | The first instant after the other at which it shows the time, on such a day, of which there has to be one. Each day has one such instant.
nextAt :: (Monad m) => (UTCTime -> m TimeZone) -> (Day -> Bool) -> TimeOfDay -> UTCTime -> m UTCTime
nextAt offsetAt isDay time after = do
    zone <- offsetAt after
    from (localDay (utcToLocalTime zone after))
  where
    from day
        | isDay day = instantOf offsetAt (LocalTime day time) >>= \due -> if due > after then pure due else from (succ day)
        | otherwise = from (succ day)

-- | Of a time that there is twice it is the first, and one that is skipped is as long after the change as it would have been: 2:30 is then 3:30.
instantOf :: (Monad m) => (UTCTime -> m TimeZone) -> LocalTime -> m UTCTime
instantOf offsetAt local = do
    -- the offset of a day before, which is still so unless the clocks have been changed since
    early <- (`localTimeToUTC` local) <$> offsetAt (addUTCTime (-nominalDay) (localTimeToUTC utc local))
    zone <- offsetAt early
    let late = localTimeToUTC zone local
    zone' <- offsetAt late
    pure (if zone' == zone then late else early)
