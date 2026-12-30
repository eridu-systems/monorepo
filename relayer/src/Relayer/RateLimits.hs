-- | The subscription's usage windows as Claude Code last reported them (its @rate_limit_event@ lines), by the names @5h@, @7d@ and @overage@.
--
-- Meant to be imported qualified, as @RateLimits@.
module Relayer.RateLimits (
    Windows,
    parse,
    hear,
) where

import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)

-- | Each window's utilization and the time it resets (seconds since the epoch), by the name in the response headers.
type Windows = Map.Map Text (Double, Double)

headerName :: Text -> Maybe Text
headerName = \case
    "five_hour" -> Just "5h"
    "seven_day" -> Just "7d"
    "seven_day_overage_included" -> Just "overage"
    _ -> Nothing

-- | The windows of a @rate_limit_info@ object. One that refuses requests is used up, whatever its utilization, and has its reset beside the windows.
parse :: Aeson.Object -> Aeson.Types.Parser Windows
parse info = do
    windows <- info .:? "unifiedWindows" .!= mempty
    status <- info .:? "status"
    refusing <- if status == Just ("rejected" :: Text) then (,) <$> info .:? "rateLimitType" <*> info .:? "resetsAt" else pure (Nothing, Nothing)
    let usedUp = case refusing of
            (Just window, Just reset) | Just name <- headerName window -> Map.singleton name (1, reset)
            _ -> mempty
    (usedUp <>) . Map.fromList . Maybe.catMaybes <$> traverse reading (Aeson.KeyMap.toList windows)
  where
    reading (key, value) = case headerName (Aeson.Key.toText key) of
        Nothing -> pure Nothing
        Just name -> Aeson.withObject "window" (\window -> Just . (,) name <$> ((,) <$> window .: "utilization" <*> window .: "resetsAt")) value

-- | Takes the windows a report names over those held; the others keep their last reading.
hear :: IORef.IORef Windows -> Windows -> IO ()
hear held windows = IORef.atomicModifyIORef' held \earlier -> (windows <> earlier, ())
