-- | Times by the clock on the wall in America/New_York, around the changes of 2027.
module WallClockSpec (tests) where

import Data.Functor.Identity (Identity (..))
import Data.Time (Day, DayOfWeek (..), TimeOfDay (..), TimeZone (..), UTCTime, dayOfWeek)
import Merkavah.WallClock
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "the clock on the wall"
        [ testCase "a time each day is the same when the clocks have changed" do
            rings daily (TimeOfDay 9 15 0) "2027-03-13 09:00:00Z" @?= map read ["2027-03-13 14:15:00Z", "2027-03-14 13:15:00Z", "2027-03-15 13:15:00Z"]
            rings daily (TimeOfDay 9 15 0) "2027-11-06 09:00:00Z" @?= map read ["2027-11-06 13:15:00Z", "2027-11-07 14:15:00Z", "2027-11-08 14:15:00Z"]
        , testCase "so is one each week" do
            rings weekly (TimeOfDay 9 15 0) "2027-03-07 09:00:00Z" @?= map read ["2027-03-07 14:15:00Z", "2027-03-14 13:15:00Z", "2027-03-21 13:15:00Z"]
            rings weekly (TimeOfDay 9 15 0) "2027-10-31 09:00:00Z" @?= map read ["2027-10-31 13:15:00Z", "2027-11-07 14:15:00Z", "2027-11-14 14:15:00Z"]
        , testCase "a time that is skipped comes once, an hour later by the clock" do
            rings daily (TimeOfDay 2 30 0) "2027-03-13 05:00:00Z" @?= map read ["2027-03-13 07:30:00Z", "2027-03-14 07:30:00Z", "2027-03-15 06:30:00Z"]
        , testCase "a time that there is twice comes once, the first time" do
            rings daily (TimeOfDay 1 30 0) "2027-11-06 04:00:00Z" @?= map read ["2027-11-06 05:30:00Z", "2027-11-07 05:30:00Z", "2027-11-08 06:30:00Z"]
        ]
  where
    daily = const True
    weekly = (== Sunday) . dayOfWeek

-- | The first three after an instant.
rings :: (Day -> Bool) -> TimeOfDay -> String -> [UTCTime]
rings isDay time = take 3 . drop 1 . iterate (runIdentity . nextAt (Identity . newYork) isDay time) . read

-- | Its offset in 2027.
newYork :: UTCTime -> TimeZone
newYork instant
    | instant >= read "2027-03-14 07:00:00Z" && instant < read "2027-11-07 06:00:00Z" = TimeZone (-240) True "EDT"
    | otherwise = TimeZone (-300) False "EST"
