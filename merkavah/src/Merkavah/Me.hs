-- | An agent, for what it does by its own statements: those functions take it first.
module Merkavah.Me (Me (..), meOn, asMe) where

import Kushim (Ledger, Mark)

-- | An agent's ledger and the mark of its branch, and where a file is that its text names.
data Me = Me
    { opening :: forall a. (Ledger -> IO a) -> IO a
    , branch :: Mark
    , fileAt :: FilePath -> IO FilePath
    }

-- | The agent on the branch of a ledger that is open.
meOn :: Ledger -> Mark -> Me
meOn ledger branch = Me{opening = \action -> action ledger, branch, fileAt = pure}

-- | Runs the action on the agent's ledger, with the mark of its branch.
asMe :: Me -> (Ledger -> Mark -> IO a) -> IO a
asMe Me{opening, branch} action = opening (`action` branch)
