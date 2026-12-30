-- | The tools of the agent's MCP servers, as functions in its Haskell session: a module for each server, by its name with a capital letter.
--
-- > useServer "linear"
-- > docOf "Linear.createIssue"
-- > Linear.createIssue [#team "FARM", #title "Count the goats", #filter [#state "open", #limit 5]]
-- > mapM_ (\\title -> Linear.createIssue [#team "FARM", #title title]) ["Goats", "Sheep"]
--
-- Each takes one JSON object, written as "Nisaba.Object" has it. Arguments that aren't what the tool's schema asks for throw before anything is sent, and say what there is instead.
module Merkavah.MCP.Session (useServer, login, Result (..), Content (..)) where

import Control.Exception (throwIO)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Merkavah.Agent (onBranch)
import Merkavah.MCP.Call
import Merkavah.MCP.Content (Content (..))
import Merkavah.MCP.Module (moduleName)
import Merkavah.MCP.Server (moduleOn, waitingOn)
import Merkavah.Me (asMe)
import Merkavah.Session (current)
import Replumb.Files (filesFrom)
import Replumb.Haskell (Name (..), Namespace (Modules))
import Replumb.Introspection (load, runInput, unscope)
import Replumb.Scope (variable)

-- | Compiles the server's tools, as they are now, to a module of the session, and imports it qualified: @useServer "linear"@ makes @Linear@. It stays through restarts and in forks. If the server was never reached yet this does nothing, and an event says when it is there.
useServer :: Text -> IO ()
useServer name = do
    -- the header runs without an agent too, for the prompt's documentation
    isAgent <- isJust <$> variable "MERKAVAH_BRANCH"
    found <- if isAgent then current >>= \me -> asMe me \ledger own -> onBranch ledger own (moduleOn name) else pure []
    for_ found \path -> do
        load (filesFrom (pure [path]))
        unscope (Name (Just Modules) (moduleName name))
        void (runInput ("import " <> moduleName name <> " qualified"))

-- | Ends the login at the server of this name, given the address that the browser was sent to, whether or not it found a page there.
login :: Text -> Text -> IO ()
login name address =
    current >>= (`asMe` \ledger own -> onBranch ledger own (waitingOn name)) >>= \case
        server : _ -> void (ask server (Login address))
        [] -> throwIO (Failed (name <> " wants no login"))
