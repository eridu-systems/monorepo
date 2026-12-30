-- | Which events a query is after.
--
-- A `Where` is a condition in SQL, of a @SELECT@ over these views, which stay as they are when the ledger's tables change:
--
-- [@event(position, ref, parent, kind, header, body)@] The events the query is over: all, or those in the past that `Kushim.at` said, and of those the ones of the kind that `ofKind` says beside it.
-- [@ledger(…)@] The same columns, of every event: a condition that counts or searches these can change as the ledger grows.
-- [@link(source, field, target)@] The refs in events: the position of the event that has the ref, the field of its header that it is in, or @body@, and the ref.
-- [@mark(name, position)@] Every mark, and the position of the event that it points at now, after `Kushim.at` too.
--
-- An event's position is its place in the order of arrival. A parent is a position too. A header is a JSON object of texts. A body that is bytes is the text @(bytes)@ here.
--
-- Only a position is looked up by an index here; an event's ref, its links and its kind are for `Kushim.get`, `links`, `since`, `from`, `upTo` and `ofKind` to find.
--
-- > ofKind "said" <> Where "length(body) > ?" [SQLInteger 100] <> links "channel" channel
module Kushim.Where (Where (Where), Sql (..), SQLData (..), ofKind, links, field, since, from, upTo, newest, oldest) where

import Data.Text (Text)
import Database.SQLite.Simple (SQLData (..))
import Kushim.Event (Ref)
import Kushim.Internal.Condition (End (..), Side (..), Sql (..), Where (..))

-- | The events of this kind.
ofKind :: Text -> Where
ofKind = Kind

-- | The events with this ref in this field of their header, or in their @body@: @links "answers" question@.
links :: Text -> Ref -> Where
links = Links

-- | The events whose header has this value in this field: @field "by" "alice"@. No index helps here, so each event that the other conditions leave is read.
field :: Text -> Text -> Where
field name value = Where "header ->> ('$.\"' || ? || '\"') = ?" [SQLText name, SQLText value]

-- | The events that arrived after this one.
since :: Ref -> Where
since = Beside After

-- | The event and those that arrived after it.
from :: Ref -> Where
from = Beside From

-- | The event and those that arrived before it.
upTo :: Ref -> Where
upTo = Beside UpTo

-- | The last so many of the events that meet the condition.
newest :: Int -> Where -> Where
newest = Most Newest

-- | The first so many of the events that meet the condition.
oldest :: Int -> Where -> Where
oldest = Most Oldest
