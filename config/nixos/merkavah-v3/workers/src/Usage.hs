-- | What is used up of the subscriptions, as relayer knows it.
module Usage (usage, accountsFor, Account (..), Window (..), room, placesFor, workersShare, usedUpAt) where

import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime, utcToLocalZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Network.HTTP.Client (Request (..), httpLbs, newManager, parseUrlThrow, responseBody)
import Network.HTTP.Client.TLS (tlsManagerSettings)

-- | A subscription, and its two limits as far as relayer has heard of them, which it does with each answer.
data Account = Account {name :: Text, fiveHours, week :: Maybe Window}
    deriving (Eq, Show)

-- | How much of a limit is used, from 0 to 1, and when it begins anew.
data Window = Window {used :: Double, resets :: UTCTime}
    deriving (Eq, Show)

instance FromJSON Account where
    parseJSON = withObject "account" \account -> do
        windows <- account .: "windows"
        Account <$> account .: "account" <*> windows .:? "5h" <*> windows .:? "7d"

instance FromJSON Window where
    parseJSON = withObject "window" \window -> Window <$> window .: "utilization" <*> (posixSecondsToUTCTime . realToFrac <$> (window .: "resetsAt" :: Parser Double))

-- | The accounts that serve the model at the relayer of this address (@http://127.0.0.1:8200/v1@), whose key is in the file.
accountsFor :: Text -> FilePath -> Text -> IO [Account]
accountsFor relayer keyFile model = do
    key <- Char8.strip <$> Char8.readFile keyFile
    request <- parseUrlThrow (Text.unpack (relayer <> "/usage?model=" <> model))
    manager <- newManager tlsManagerSettings
    answer <- httpLbs request{requestHeaders = [("x-api-key", key)]} manager
    either (ioError . userError) pure (eitherDecode (responseBody answer))

-- | How much of an account's week, and of its five hours, workers may have used up by the reset. The rest is for whoever talks with people.
workersShare :: Double
workersShare = 0.9

-- | How much of the week workers may have used up at the time. In its last twelve hours the reserve shrinks to nothing, as what is left then is gone afterwards: it always has a little more for each hour to come than a week has on average.
allowed :: UTCTime -> Window -> Double
allowed time week = 1 - (1 - workersShare) * min 1 (realToFrac (diffUTCTime week.resets time) / (12 * 3600))

-- | How many workers the accounts have room for at the time: one for each whose week is used up, of what workers may use, as far as it is over, and more or fewer as more or less is left than that. One whose five hours are used up as far as workers may has none.
room :: UTCTime -> [Account] -> Double
room time = sum . map share
  where
    share account
        | maybe False (\window -> window.resets > time && window.used >= workersShare) account.fiveHours = 0
        | otherwise = case account.week of
            Just week | week.resets > time -> max 0 (1 - week.used / allowed time week) / max 0.01 (realToFrac (diffUTCTime week.resets time / weekLong))
            _ -> 1

-- | 'room' in whole workers, to the nearest: one goes on a little ahead of the pace, and none once there is room for less than half of one.
placesFor :: UTCTime -> [Account] -> Int
placesFor time = floor . (+ 0.5) . room time

weekLong :: NominalDiffTime
weekLong = 7 * 24 * 3600

-- | When what workers may use of the week is used up if it goes on as it has since the week began, unless it lasts, as it does if 'room' is 1 or more.
usedUpAt :: UTCTime -> Window -> Maybe UTCTime
usedUpAt time week
    | week.resets > time && week.used > 0 && end < week.resets = Just end
    | otherwise = Nothing
  where
    begin = addUTCTime (-weekLong) week.resets
    end = addUTCTime (diffUTCTime time begin * realToFrac (allowed time week / week.used)) begin

-- | Prints how much of the Claude subscriptions is used, of five hours and of the week, and when each begins anew, and whether they last at this pace.
usage :: IO ()
usage = do
    accounts <- accountsFor "http://127.0.0.1:8200/v1" "/data/relayer/api-key" "claude-opus-5-6"
    for_ accounts \account -> do
        five <- shown "of five hours, until %H:%M" account.fiveHours
        week <- shown "of the week, until %A %H:%M" account.week
        Text.IO.putStrLn (account.name <> ": " <> Text.pack (intercalate ", " (five <> week)))
    time <- getCurrentTime
    outlooks <- traverse (outlook time) accounts
    putStrLn ("At this pace, but for the reserve, " <> intercalate ", " outlooks <> ".")
  where
    shown until' = maybe (pure []) \window -> do
        time <- local until' window.resets
        pure [show (round (100 * window.used) :: Int) <> "% " <> time]
    outlook time account =
        (Text.unpack account.name <>) <$> case account.week >>= usedUpAt time of
            Nothing -> pure " lasts"
            Just end | end <= time -> pure " is used up"
            Just end -> local " is used up on %A %H:%M" end
    local format time = formatTime defaultTimeLocale format <$> utcToLocalZonedTime time
