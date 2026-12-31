-- | A feed: an agent that wakes also hears what came of the channels that it wasn't in, by folds of them.
--
-- > nammu =
-- >     conversation …
-- >         <> unlessForked (readFeed (Just board) (const True))
--
-- The folds are written once for all, by one agent that hears the channels:
--
-- >         <> unlessForked (writeFeed opus{effort = Low} (Just board) [Channel.channels board, Discord.channels ["#general"]])
--
-- With @Nothing@ for the board they are on the ledger of the agents themselves.
module Merkavah.Feed (readFeed, writeFeed, feed, about) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import Kushim (Mark)
import Merkavah.Agent (Agent)
import Merkavah.Channel.Internal (Served)
import Merkavah.Feed.Reading (readFeed)
import Merkavah.Feed.Writing (writeFeed)

-- | 'readFeed', as programs from before it call it.
feed :: [Maybe Served] -> () -> Mark -> Agent
feed places () = foldMap (\place -> readFeed (Just place) (const True)) (catMaybes places)

-- | Nothing is chosen any more.
about :: [Text] -> ()
about _ = ()
