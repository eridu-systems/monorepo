-- | Agents. One is a program: a `main` that says which model it talks to, what the model sees, and what else it does.
--
-- > main :: IO ()
-- > main = do
-- >     haskell <- Replumb.tool "import Merkavah.Talk\nimport Merkavah.Web" ["reply", "search"]
-- >     merkavah (withForks (nammu haskell) "nammu")
-- >
-- > nammu :: Tool -> Mark -> Agent
-- > nammu haskell =
-- >     prompt [("nammu", "You are Nammu. You keep the barley accounts.")]
-- >         <> conversation opus haskell (prompted (Folding.past opus))
-- >         <> Folding.writeFolds opus
-- >
-- > opus :: Model
-- > opus = (model anthropic "claude-opus-5-6"){effort = High, thoughts = Titles}
-- >
-- > anthropic :: Endpoint
-- > anthropic = Endpoint{url = "https://api.anthropic.com/v1", key = KeyFile "/home/me/anthropic-key", kind = Messages}
--
-- Each part of an agent is a function from the branch that it works on, by its mark, and `<>` runs them at once. The branches of a user's agents are in one ledger. All that the agent knows is on it: what to do next is read from it, so an agent that is stopped goes on where it was, and a fork is another branch.
module Merkavah (
    merkavah,
    ownBranch,
    Agent (..),
    follow,
    wakeWhen,
    withForks,
    unlessForked,
    openTo,
    Address (..),
    Mark (..),
    prompt,
    prompted,
    conversation,
    Tool (..),
    Projection,
    Model (..),
    LateResults (..),
    EffortChange (..),
    model,
    Endpoint (..),
    Kind (..),
    Key (..),
    Effort (..),
    Thoughts (..),
) where

import Facetious (Address (..))
import Kushim (Mark (..))
import Merkavah.Agent
import Merkavah.Become (merkavah)
import Merkavah.Conversation
import Merkavah.Inference (Effort (..), Endpoint (..), Key (..), Kind (..), Thoughts (..))
import Merkavah.Model
import Merkavah.Projection
import Merkavah.Prompt
import Merkavah.Run
import Merkavah.Tool (Tool (..))
