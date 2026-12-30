-- | The SQL of a query: what "Kushim.Where" documents, over the ledger's tables. A condition is SQL that a client wrote: "Kushim.Internal.Guard" has SQLite refuse everything but reading the ledger.
module Kushim.Internal.Views (Scope (..), Span (..), select, Sought (..), spans) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim.Event (Ref (..))
import Kushim.Internal.Condition (End (..), Side (..), Sql (..), Where (..))
import Kushim.Where (SQLData (..))

-- | The events that queries see: all, or those of a stretch of history, newest first.
data Scope = Everywhere | Past [Span]

-- | Of the chain, the events at the positions after @low@ up to @high@.
data Span = Span {chain, low, high :: Int64}

-- | An event by its ref, or those that meet the condition.
data Sought = Named Ref | Meeting Where

-- | What is sought, oldest first: ref, the parent's ref, kind, header, text, and bytes if it has those.
select :: Scope -> Sought -> (Text, [SQLData])
select scope sought =
    ( "WITH ledger AS NOT MATERIALIZED (SELECT "
        <> columns
        <> " FROM main.kushim_events AS events), \
           \link AS NOT MATERIALIZED (SELECT source, field, target FROM main.kushim_links), \
           \mark AS NOT MATERIALIZED (SELECT name, position FROM main.kushim_marks), \
           \event AS NOT MATERIALIZED ("
        <> Text.intercalate " UNION ALL " ["SELECT " <> columns <> " FROM main.kushim_events AS events" <> part <> kindCondition | part <- parts]
        <> ") SELECT events.ref, coalesce((SELECT before.ref FROM main.kushim_events AS before WHERE before.position = events.parent), events.missing), events.kind, events.header, events.body, (SELECT bytes FROM main.kushim_bytes WHERE position = events.position) \
           \FROM main.kushim_events AS events WHERE events.position IN (SELECT position FROM event WHERE ("
        <> condition
        <> ")) ORDER BY events.position"
    , concatMap (const kindValues) parts <> values
    )
  where
    columns = "events.position, events.ref, events.parent, events.kind, events.header, events.body"
    (kindCondition, kindValues, (condition, values)) = case sought of
        Named (Ref ref) -> ("", [], ("position = (SELECT position FROM main.kushim_events WHERE ref = ?)", [SQLText ref]))
        Meeting wanted -> case kindsIn wanted of
            own : _ -> (" AND events.kind = ?", [SQLText own], written wanted)
            [] -> ("", [], written wanted)
    parts = case scope of
        Everywhere -> [" WHERE TRUE"]
        Past [] -> [" WHERE FALSE"]
        Past stretches -> past stretches

number :: Int64 -> Text
number = Text.pack . show

-- | The condition over the view @event@.
written :: Where -> (Text, [SQLData])
written = \case
    Where (Sql condition) values -> (condition, values)
    Both left right ->
        let (one, oneValues) = written left
            (other, otherValues) = written right
         in ("(" <> one <> ") AND (" <> other <> ")", oneValues <> otherValues)
    Kind own -> ("kind = ?", [SQLText own])
    Links field (Ref target) -> ("position IN (SELECT source FROM main.kushim_links WHERE target = ? AND field = ?)", [SQLText target, SQLText field])
    Beside side (Ref ref) -> ("position " <> (case side of After -> ">"; From -> ">="; UpTo -> "<=") <> " (SELECT position FROM main.kushim_events WHERE ref = ?)", [SQLText ref])
    Most end count inner ->
        let (condition, values) = written inner
            order = case end of Newest -> "DESC"; Oldest -> "ASC"
         in ("position IN (SELECT position FROM event WHERE (" <> condition <> ") ORDER BY position " <> order <> " LIMIT ?)", values <> [SQLInteger (fromIntegral (max 0 count))])

-- | The kinds that every event has to be of for the condition to hold, and those that a `Most` in it counts, so that nothing else needs to be read.
kindsIn :: Where -> [Text]
kindsIn = \case
    Kind own -> [own]
    Both left right -> filter (allowedBy right) (kindsIn left) <> filter (allowedBy left) (kindsIn right)
    Most _ _ inner -> kindsIn inner
    _ -> []
  where
    allowedBy condition own = case condition of
        Both left right -> allowedBy left own && allowedBy right own
        Most _ _ inner -> own `elem` kindsIn inner
        _ -> True

-- | The parts that a stretch of history is made of, each of which SQLite goes through in the order of position, by an index, so that a query for the newest events reads no more than it needs.
--
-- The two newest spans, where most queries end, are a part each: compiling many parts costs more than it saves. The rest are one, however many they are: a @CROSS JOIN@, so that SQLite walks the events of that time in order and looks each one's chain up.
past :: [Span] -> [Text]
past stretches = map alone newer <> [together older | not (null older)]
  where
    (newer, older) = splitAt 2 stretches
    alone Span{chain, low, high} = " WHERE events.chain = " <> number chain <> within low high
    together several =
        " CROSS JOIN (SELECT column1 AS chain, column2 AS low, column3 AS high FROM (VALUES "
            <> Text.intercalate ", " ["(" <> number chain <> ", " <> number low <> ", " <> number high <> ")" | Span{chain, low, high} <- several]
            <> ")) AS span ON span.chain = events.chain AND events.position > span.low AND events.position <= span.high WHERE TRUE"
            <> within (minimum (map (.low) several)) (maximum (map (.high) several))
    within low high = " AND events.position > " <> number low <> " AND events.position <= " <> number high

-- | Gives the `Span`s of what is seen up to the first position, less what is handled up to the second, if any: chain, low and high, newest first. They follow one another: a chain begins after the event that it left.
--
-- @walk@ goes back from both, a chain at a time, until they are on the same one (or the first has no more). It steps back the one whose chain began later: that chain can't be in the other's past. So it goes no further than where the two pasts meet, and `Kushim.follow` doesn't read a long history again for each event.
spans :: Int64 -> Maybe Int64 -> Text
spans upTo handled =
    "WITH RECURSIVE walk (chain, high, handled_chain, handled_high) AS (\
    \SELECT events.chain, events.position, coalesce(handled.chain, 0), coalesce(handled.position, 0) FROM kushim_events AS events LEFT JOIN kushim_events AS handled ON handled.position = "
        <> maybe "NULL" number handled
        <> " WHERE events.position = "
        <> number upTo
        <> " \
           \UNION ALL SELECT before.chain, before.position, handled_chain, handled_high FROM walk JOIN kushim_events AS first ON first.position = walk.chain JOIN kushim_events AS before ON before.position = first.parent WHERE walk.chain > handled_chain \
           \UNION ALL SELECT walk.chain, high, coalesce(before.chain, 0), coalesce(before.position, 0) FROM walk JOIN kushim_events AS first ON first.position = handled_chain LEFT JOIN kushim_events AS before ON before.position = first.parent WHERE walk.chain < handled_chain) \
           \SELECT * FROM (SELECT chain, iif(chain = handled_chain, handled_high, chain - 1) AS low, high FROM walk WHERE chain >= handled_chain) WHERE low < high ORDER BY high DESC"
