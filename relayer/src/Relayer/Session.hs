-- | A session as the server holds it for a client: a conversation that a CLI's process keeps, whichever the CLI is ("Relayer.ClaudeCode.Session", "Relayer.Antigravity.Session").
--
-- A session answers one request at a time: 'exchange' gives it the request's new input and streams the model's reply until the model stops, or calls tools, which ends the reply too, with the session waiting for their results as the next input.
--
-- Meant to be imported qualified, as @Session@.
module Relayer.Session (
    Session (..),
    Input (..),
    Pending (..),
    Failure (..),
    kindOfStatus,
    Outcome (..),
    Generation (..),
    outcomeOf,
    Origin (..),
) where

import Data.Aeson qualified as Aeson
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.ToolBridge qualified as ToolBridge

-- | A session, which a shim of its process asks the server about by its @bridgeKey@, and whose @calls@ are those it has made of the request's tools.
--
-- @exchange@ gives the session its input and passes on what the model says, event by event, until it stops. It throws if the process can't be started or can't be written to; a reply that can't be completed is a failure. @suspend@ stops the process of an idle session and keeps what the next input resumes it from. @refresh@, for a model whose prompt cache can be kept alive, reads that cache, and fails if it can't. @discard@ ends the session for good: the process, the calls it waits on and what it kept.
data Session = Session
    { bridgeKey :: Text
    , calls :: ToolBridge.Calls
    , exchange :: Messages.Request -> Input -> (Event.Event -> IO ()) -> IO (Either Failure Outcome)
    , suspend :: IO ()
    , refresh :: Maybe (IO (Either Text ()))
    , discard :: IO ()
    }

-- | A call of a tool that the model made and the client hasn't answered.
data Pending = Pending {callID :: Text, name :: Text, input :: Aeson.Value}
    deriving (Eq, Show)

-- | What a session is given: a user message, the answers to the calls that are pending, each with the answer, or nothing: a new session whose history ends in the user message that the model answers next.
data Input = Message [Messages.Block] | Results [(Pending, ToolBridge.Answer)] | Continue

-- | Why a request has no reply: the session broke, which a new session may get over, or the model's API refused the request with this status and error, which another session would meet again.
data Failure = Broken Text | Rejected {status :: Int, kind :: Text, message :: Text}
    deriving (Eq, Show)

-- | The type of the API's error for an HTTP status.
kindOfStatus :: Int -> Text
kindOfStatus = \case
    400 -> "invalid_request_error"
    401 -> "authentication_error"
    402 -> "billing_error"
    403 -> "permission_error"
    404 -> "not_found_error"
    413 -> "request_too_large"
    429 -> "rate_limit_error"
    529 -> "overloaded_error"
    _ -> "api_error"

-- | What the model said before it stopped: its blocks, the message a non-streaming response is, why it stopped, the tool calls it waits for, and the model's own time, if the CLI says it.
data Outcome = Outcome {content :: [Messages.Block], message :: Maybe Aeson.Value, stopReason :: Text, pending :: [Pending], generation :: Maybe Generation}

-- | The model's part of a request as the CLI measured it: the seconds until its first token and from that to its last, and how many of the tokens were thought.
data Generation = Generation {firstToken :: Double, writing :: Double, thoughts :: Int}
    deriving (Eq, Show)

-- | Whether a request went on in a session that was held for its conversation, in a new one that was given the history, or in none, as an API was asked.
data Origin = Held | Seeded | Sessionless
    deriving (Eq, Show)

-- | What a finished response's events add up to: a response that stopped for a tool call waits for the results of those calls.
outcomeOf :: Event.Reply -> Outcome
outcomeOf finished =
    Outcome
        { content
        , message = Event.replyMessage finished
        , stopReason = Maybe.fromMaybe "end_turn" (Event.stopReason finished)
        , pending = [Pending{callID, name, input} | Messages.ToolUseBlock{callID, name, input} <- content, Event.stopReason finished == Just "tool_use"]
        , generation = Nothing
        }
  where
    content = Event.replyContent finished
