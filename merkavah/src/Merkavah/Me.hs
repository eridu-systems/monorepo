-- | An agent, for what it does by its own statements: those functions take it first.
module Merkavah.Me (Me (..), meOn, asMe) where

import Kushim (Ledger, Mark)
import Merkavah.Artifact (Site)

-- | An agent's ledger and the mark of its branch, where a file is that its text names, and where its web pages are shared.
data Me = Me
    { opening :: forall a. (Ledger -> IO a) -> IO a
    , branch :: Mark
    , fileAt :: FilePath -> IO FilePath
    , site :: IO (Maybe Site)
    }

-- | The agent on the branch of a ledger that is open.
meOn :: Ledger -> Mark -> Me
meOn ledger branch = Me{opening = \action -> action ledger, branch, fileAt = pure, site = pure Nothing}

-- | Runs the action on the agent's ledger, with the mark of its branch.
asMe :: Me -> (Ledger -> Mark -> IO a) -> IO a
asMe Me{opening, branch} action = opening (`action` branch)
