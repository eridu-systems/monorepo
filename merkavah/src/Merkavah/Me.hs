-- | An agent, for what it does by its own statements: those functions take it first.
module Merkavah.Me (Me (..), meOn, asMe, knows, mustKnow) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Kushim (Ledger, Mark (..))
import Kushim qualified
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

-- | Whether the mark is the branch or something the branch keeps for itself, such as where its program last started.
knows :: Mark -> Mark -> Bool
knows branch mark = mark == branch || Text.isPrefixOf (branch.name <> "/") mark.name

-- | Complains unless the ledger has heard of the branch, so that an agent put together out of one agent's ledger and another's branch is found out at once rather than by finding nothing ever after. A ledger with no marks at all is let be: that is what a new agent's looks like before its program has started.
mustKnow :: Ledger -> Mark -> IO ()
mustKnow ledger branch = do
    marks <- Map.keys <$> Kushim.transact ledger Kushim.marks
    case marks of
        _ : _ | not (any (knows branch) marks) -> ioError (userError (Text.unpack ("this ledger has never heard of " <> branch.name <> ", and so has nothing to look in; it has " <> Text.intercalate ", " [name | Mark{name} <- marks])))
        _ -> pure ()
