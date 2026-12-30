-- | A ledger on another machine, or of another user, over "Facetious". `withRemoteLedger` gives a `Kushim.Ledger` like any other. Who serves one says whom it lets in, and to what:
--
-- > serve Listener{keys, socket} accessOf \access connection -> serveLedger access ledger connection
module Kushim.Remote (Access (..), serveLedger, withRemoteLedger) where

import Kushim.Internal.Remote (serveLedger, withRemoteLedger)
import Kushim.Internal.Transaction (Access (..))
