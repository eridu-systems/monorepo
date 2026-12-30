-- | Alarms, which wake an agent at a time. They are events, so they outlast the program, and a fork has those that were set before it began.
--
-- Meant to be imported qualified, as @Alarm@.
module Merkavah.Alarm (ringing, daily, weekly, set, cancel) where

import Control.Monad (forever, void)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, DayOfWeek, TimeOfDay, UTCTime, dayOfWeek, defaultTimeLocale, formatTime, getCurrentTime, getTimeZone, utcToLocalZonedTime)
import Kushim (Entry (..), Event (..), Ledger, Mark, Mode (..), Ref, Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Me (Me, asMe)
import Merkavah.Moment (Moment (..), exactly, fromExactly, instant, now, shown, sleepUntil)
import Merkavah.WallClock (nextAt)

-- | An alarm by its name, which replaces one of the same name.
data Alarm = Alarm {name :: Text, due :: Moment, text :: Text}

dueAt :: Text -> Moment -> [(Text, Text)]
dueAt name due = [("name", name), ("due", shown due), (".due", exactly due)]

dueOf :: Entry -> Maybe Moment
dueOf entry = known ".due" entry >>= fromExactly

-- | Rings the alarms that are set on the branch, each once, and late if the agent wasn't running.
ringing :: Mark -> Agent
ringing branch = Agent \ledger -> forever do
    (end, alarm) <- awaitOn ledger branch (listToMaybe . sortOn (.due) . Map.elems <$> pending)
    whileAt ledger branch end (sleepUntil (instant alarm.due) >> ring ledger branch end alarm)

-- | Rings each day at the time of the clock on the wall.
daily :: TimeOfDay -> Text -> Mark -> Agent
daily time = onDays (const True) time ("daily at " <> clock time)

-- | Rings each week, on that day at that time of the clock on the wall. One that is at the same time as another takes its place.
weekly :: DayOfWeek -> TimeOfDay -> Text -> Mark -> Agent
weekly day time = onDays ((== day) . dayOfWeek) time ("weekly on " <> Text.show day <> " at " <> clock time)

clock :: TimeOfDay -> Text
clock = Text.pack . formatTime defaultTimeLocale "%H:%M"

onDays :: (Day -> Bool) -> TimeOfDay -> Text -> Text -> Mark -> Agent
onDays isDay time name text branch = Agent \ledger -> do
    started <- getCurrentTime
    forever do
        (end, rang) <- awaitOn ledger branch (Just <$> Kushim.query (Kushim.newest 1 (Kushim.field "name" name <> ofKind "alarm")))
        due <- nextAt getTimeZone isDay time (maybe started instant (listToMaybe rang >>= dueOf))
        due' <- Moment <$> utcToLocalZonedTime due
        whileAt ledger branch end (sleepUntil due >> ring ledger branch end Alarm{name, due = due', text})

-- | Wakes the agent at the time with the text, once: @set me "goats" tomorrow "feed them"@. Another alarm of the name is replaced.
set :: Me -> Text -> UTCTime -> Text -> IO ()
set me name time text = asMe me \ledger own -> do
    due <- Moment <$> utcToLocalZonedTime time
    void (Kushim.transact ledger (Kushim.extend own (newEvent ".alarm-set" (dueAt name due) text)))

cancel :: Me -> Text -> IO ()
cancel me name = asMe me \ledger own -> void (Kushim.transact ledger (Kushim.extend own (newEvent ".alarm-cancelled" [("name", name)] "")))

-- | The alarms that are to ring yet, by name.
pending :: Transaction RO (Map Text Alarm)
pending = Map.mapMaybe id . foldl' next Map.empty <$> Kushim.query (ofKinds [".alarm-set", ".alarm-cancelled", "alarm"])
  where
    next alarms entry = case known "name" entry of
        Just name
            | entry.event.kind == ".alarm-set" -> Map.insert name ((\due -> Alarm{name, due, text = entry.event.text}) <$> dueOf entry) alarms
            | otherwise -> Map.delete name alarms
        Nothing -> alarms

ring :: Ledger -> Mark -> Ref -> Alarm -> IO ()
ring ledger branch end Alarm{name, due, text} = do
    at <- now
    void
        ( appendAfter ledger branch end do
            rang <- Kushim.extend branch (newEvent "alarm" (dueAt name due <> timed at) text)
            void (Kushim.extend branch (woken rang))
        )
