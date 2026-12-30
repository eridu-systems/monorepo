-- | MCP servers, for an agent's @main.hs@. The functions that a server's tools become are for the agent's statements ("Merkavah.MCP.Session").
--
-- > haskell <- Replumb.tool "import Merkavah.Talk\nimport Merkavah.MCP.Session\nuseServer \"linear\" -- issues and projects" […]
-- > …
-- > nammu haskell =
-- >     conversation …
-- >         <> Mcp.server "linear" (Command "npx" ["linear-mcp"])
-- >         <> Mcp.server "mail" (Address "wss://mail.example/mcpl" (Token (Text.readFile "mail-token")))
-- >         <> wakeWhen "pushed" (Mcp.from "mail")
--
-- The header's line is all that the prompt has of a server, in the words of whoever wrote @main.hs@. What a server says of itself is only ever in what a statement shows, in quotes.
--
-- Meant to be imported qualified, as @Mcp@, but for 'Transport' and 'Login'.
module Merkavah.MCP (server, Transport (..), Login (..), from, tagged) where

import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry, Mark)
import Merkavah.Agent (Agent (..))
import Merkavah.Event (known)
import Merkavah.MCP.Server

-- | Keeps the server of this name connected for as long as the agent runs, and calls its tools for the agent's statements and those of its forks. One that ends or can't be reached is tried again, soon at first and then each minute.
--
-- It puts these on the agent's branch, and none wakes it by itself:
--
-- * @tools@, when the server is there for the first time, or its functions aren't what they were: the line to run, and the functions that came and went, with the names of their arguments. The session has the old ones until it says 'Merkavah.MCP.Session.useServer' again.
-- * @server@, when it has been away for half a minute, when it is back, when it wants a login, and when it pushed too much.
-- * @pushed@, for what an MCPL server says by itself, a channel's messages too: @from@ is the server, and @in@ the channel, @by@ who wrote it, @id@ the message and @tags@ its tags, in the server's words. The server is told that it is accepted once it is in the ledger.
--
-- All of these together are no more than 60,000 characters at once and 1,000 a minute after that, and what a server pushes beyond is refused. An answer of more than 8 MB is left out.
--
-- An MCPL server is granted @tools@, @pushEvents@, @channels.register@ and @channels.incoming@. What would let it add to a context, ask for inferences or follow them is refused, as are MCP's own sampling and elicitation.
server :: Text -> Transport -> Mark -> Agent
server name transport branch = Agent \ledger -> do
    given <- settings
    let Agent start = serverWith given name transport branch
    start ledger

-- | Whether the server of this name pushed it. An agent has one @wakeWhen "pushed"@, which joins all its tests: @\\event -> Mcp.from "mail" event || Mcp.tagged "chat:mention" event@.
from :: Text -> Entry -> Bool
from name entry = known "from" entry == Just name

-- | Whether the server gave it this tag, which proves nothing.
tagged :: Text -> Entry -> Bool
tagged tag entry = maybe False (elem tag . Text.words) (known "tags" entry)
