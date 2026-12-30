-- | Where an agent's statements run, which can be another machine.
module Merkavah.Teleport (teleport, whereabouts, moved) where

import Control.Monad (void)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Kushim (Entry (..), Mark, Mode (..), Ref, Transaction, ofKind)
import Kushim qualified
import Merkavah.Event (newEvent, timed)
import Merkavah.Me (Me, asMe)
import Merkavah.Moment (Moment, now)

-- | Your session goes to this machine, and back in the same way: @teleport me "mattock"@. Your next call runs there, in a home of yours, with all that you defined and bound that can be saved. Your files stay behind, and git or @rsync@ brings them.
teleport :: Me -> Text -> IO ()
teleport me machine = asMe me \ledger branch -> do
    at <- now
    void (Kushim.transact ledger (moved at machine branch))

moved :: Moment -> Text -> Mark -> Transaction RW Ref
moved at machine branch = Kushim.extend branch (newEvent ".teleported" (timed at) machine)

-- | The machine that the agent went to last, and the event by which it did.
whereabouts :: Transaction RO (Maybe (Ref, Text))
whereabouts = fmap (\entry -> (entry.ref, entry.event.text)) . listToMaybe <$> Kushim.query (Kushim.newest 1 (ofKind ".teleported"))
