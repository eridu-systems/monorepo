-- | Where messages are said, for who folds them.
module Merkavah.Feed.Source (Source (..), Channel (..), foldsMark) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Kushim (Entry, Event, Ledger, Mark (..), Mode (RO), Transaction, Where)

-- | Its name, and what opens its ledger for the agent on the branch.
data Source = Source {name :: Text, opened :: forall a. Ledger -> Mark -> (Ledger -> IO a) -> IO a, channels :: Mark -> Transaction RO (Map Text Channel)}

-- | The branch that it is on, the events there that are its own, and what a model is shown of one. That is the same in a fork of the channel.
data Channel = Channel {branch :: Mark, own :: Where, shownAs :: Entry -> Transaction RO Event}

-- | Where the folds of the channel are kept.
foldsMark :: Text -> Mark
foldsMark channel = Mark (channel <> "/folds")
