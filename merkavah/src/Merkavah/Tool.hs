-- | The one tool that an agent's model has.
module Merkavah.Tool (Tool (..), Calls (..), Answer (..), unanswered, openCalls, answering) where

import Control.Concurrent.Async (link, race)
import Control.Concurrent.Async.Warden (spawn, withWarden)
import Control.Monad (guard, void, when)
import Data.Aeson (Value)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Traversable (for)
import Kushim (Entry (..), Ledger, Mark, Mode (..), Ref, Transaction, ofKind)
import Kushim qualified
import Kushim.Stream (Stream (..), withStream)
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Inference (Call (..), CallID (..))
import Merkavah.Moment (now)
import Merkavah.Projection (lastRequest)

-- | A tool.
data Tool = Tool
    { name, description :: Text
    , schema :: Value
    , whileRunning :: Ref -> Text
    -- ^ What the model is told of a call that has no result yet.
    , opened :: forall a. Ledger -> Mark -> (Calls -> IO a) -> IO a
    }

-- | What runs a tool's calls, each known by its event. A call that has to stop gets an exception.
data Calls = Calls
    { run :: Ref -> Value -> IO Answer
    , resume :: Ref -> IO (Maybe Answer)
    -- ^ Waits for a call that ran on while the agent was stopped, if it did.
    , forget :: Ref -> Ref -> IO ()
    -- ^ Called once the answer to the call is in the ledger, with its event.
    }

-- | What a call came to, as the body of its event, and fields that the tool has for itself.
data Answer = Answer {failed :: Bool, fields :: [(Text, Text)], output :: Text}

-- | The calls in the answer to the request that have neither a result nor a stub ('running').
unanswered :: Ref -> Transaction RO (Map Ref Text)
unanswered request' = do
    calls <- Kushim.query (Kushim.links ".request" request' <> ofKind "call")
    told' <- if null calls then pure [] else Kushim.query (Kushim.since request' <> ofKinds ["result", "running"])
    pure (Map.withoutKeys (Map.fromList [(call.ref, idOf call) | call <- calls]) (Set.fromList (mapMaybe (linked ".call") told')))

-- | The calls that have no result.
openCalls :: Transaction RO (Map Ref Text)
openCalls = do
    fresh <- lastRequest >>= foldMap (unanswered . (.ref))
    running' <- Kushim.query (ofKind "running")
    results <- if null running' then pure [] else Kushim.query (ofKind "result")
    pure (fresh <> Map.withoutKeys (Map.fromList [(call, idOf entry) | entry <- running', Just call <- [linked ".call" entry]]) (Set.fromList (mapMaybe (linked ".call") results)))

idOf :: Entry -> Text
idOf = fromMaybe "" . known ".id"

-- | Runs each call that the model makes on the branch as it is made, beside those before it, and appends its result. A result in time is no wake, since the turn isn't over; a late one, of a call that has a stub, is.
--
-- A call is run once: for one that was running when the agent stopped the tool is asked, and if it has lost it, that is the result.
answering :: Tool -> Mark -> Agent
answering tool@Tool{opened} branch = Agent \ledger -> opened ledger branch \calls -> withWarden \warden -> do
    let mark = readerMark branch "tool"
        attend ref callID action = either (const (failure "It was stopped.")) id <$> race (stopped ref) action >>= append ref callID >>= calls.forget ref
        stopped ref = awaitOn ledger branch (guard . not . null <$> Kushim.query (Kushim.links ".call" ref <> ofKind ".stop"))
        append ref callID answer = do
            at <- now
            (end, late) <- awaitOn ledger branch (Just . not . null <$> Kushim.query (Kushim.links ".call" ref <> ofKind "running"))
            appended <- Kushim.transact ledger do
                current <- Kushim.lookup branch
                for (guard (current == Just end)) \() -> do
                    it <- Kushim.extend branch (result ref callID at late answer.failed answer.fields answer.output)
                    it <$ when late (void (Kushim.extend branch (woken it)))
            maybe (append ref callID answer) pure appended
        -- a thread that has ended is let go of, as an agent makes thousands of calls and a stack is 32 kB
        beside action = spawn warden action >>= link
    start <- maybe (beginning ledger branch) (pure . Just) =<< Kushim.transact ledger (Kushim.lookup mark)
    -- those up to the mark were begun by an earlier run
    begun <- Kushim.transact ledger (foldMap (\ref -> Kushim.at ref >> openCalls) start)
    current <- onBranch ledger branch openCalls
    mapM_ beside [attend ref callID (fromMaybe lost <$> calls.resume ref) | (ref, callID) <- Map.toList (Map.intersection current begun)]
    withStream (Kushim.followAfter ledger branch start (ofKind "call")) \stream ->
        let next =
                stream.next >>= mapM_ \entry -> do
                    -- one that no request here had for an answer came with an imported past, where it was run
                    for_ (callIn entry <* linked ".request" entry) \Call{callID = CallID callID, tool = name, arguments} -> do
                        -- what is marked is never run again
                        Kushim.transact ledger (Kushim.mark mark entry.ref)
                        beside (attend entry.ref callID (ran calls name entry.ref arguments))
                    next
         in next
  where
    ran calls name ref arguments
        | name == tool.name = calls.run ref arguments
        | otherwise = pure (failure ("There is no tool " <> name <> "."))
    lost = failure "The agent stopped, or forked, while this ran, so its answer is lost. It may have done some or all of its work."

failure :: Text -> Answer
failure text = Answer{failed = True, fields = [], output = text}
