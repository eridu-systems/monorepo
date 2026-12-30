-- | The one tool that an agent's model has.
module Merkavah.Tool (Tool (..), Calls (..), Answer (..), unanswered, unfinished, answering) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, race, race_, wait, withAsync)
import Control.Monad (guard, void, when)
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Kushim (Entry (..), Ledger, Mark, Mode (..), Ref, Transaction, ofKind)
import Kushim qualified
import Kushim.Stream (Stream (..), withStream)
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Inference (Call (..), CallID (..))
import Merkavah.Model (LateResults (..))
import Merkavah.Moment (now)
import Merkavah.Projection (lastRequest)

-- | A tool.
data Tool = Tool
    { name, description :: Text
    , schema :: Value
    , whileRunning :: Ref -> Text
    -- ^ What the model is told of a call that takes long.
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

-- | The calls in the answer to the request that the model has been told nothing of, so that it can't go on.
unanswered :: Ref -> Transaction RO (Map Ref Text)
unanswered request' = do
    calls <- Kushim.query (Kushim.links ".request" request' <> ofKind "call")
    told' <- if null calls then pure [] else Kushim.query (Kushim.since request' <> ofKinds ["result", "running"])
    pure (Map.withoutKeys (Map.fromList [(call.ref, idOf call) | call <- calls]) (Set.fromList (mapMaybe (linked ".call") told')))

-- | The calls that the model was told are still running, and are.
unfinished :: Transaction RO (Map Ref Text)
unfinished = do
    running' <- Kushim.query (ofKind "running")
    results <- if null running' then pure [] else Kushim.query (ofKind "result")
    pure (Map.withoutKeys (Map.fromList [(call, idOf entry) | entry <- running', Just call <- [linked ".call" entry]]) (Set.fromList (mapMaybe (linked ".call") results)))

idOf :: Entry -> Text
idOf = fromMaybe "" . known ".id"

-- | Runs each call that the model makes on the branch as it is made, beside those before it. Unless late results are unsupported, one that takes more than a minute, or during which the agent is woken, is answered with that for now, and its own answer wakes the agent later. One whose argument `later` is true gets two seconds and no minute, so that what fails at once still says so.
--
-- A call is run once: for one that was running when the agent stopped the tool is asked, and if it has lost it, that is the answer.
answering :: LateResults -> Tool -> Mark -> Agent
answering lateResults tool@Tool{opened} branch = Agent \ledger -> opened ledger branch \calls -> do
    let mark = readerMark branch "tool"
        answer late ref callID Answer{failed = isFailed, fields, output = text} = do
            at <- now
            answer' <- Kushim.transact ledger do
                it <- Kushim.extend branch (result ref callID at late isFailed fields text)
                it <$ when late (void (Kushim.extend branch (woken it)))
            calls.forget ref answer'
        attend patience ref callID action = withAsync (stoppable ref action) \going ->
            (if lateResults == Unsupported then Left <$> wait going else race (wait going) (race_ (threadDelay (patience * 1_000_000)) (wokenSince ref))) >>= \case
                Left done -> answer False ref callID done
                Right () -> do
                    at <- now
                    void (Kushim.transact ledger (Kushim.extend branch (running ref callID at (tool.whileRunning ref))))
                    wait going >>= answer True ref callID
        stoppable ref action = either (const (failure "It was stopped.")) id <$> race (await (not . null <$> Kushim.query (Kushim.links ".call" ref <> ofKind ".stop"))) action
        -- the model can only be asked once its answer has ended
        wokenSince ref = await do
            wakes <- Kushim.query (Kushim.oldest 1 (Kushim.since ref <> ofKind ".woken"))
            ends <- Kushim.query (Kushim.oldest 1 (Kushim.since ref <> ofKind ".answered"))
            pure (not (null wakes || null ends))
        resumed ref = fromMaybe lost <$> calls.resume ref
        await condition = void (awaitOn ledger branch (guard <$> condition))
    start <- maybe (beginning ledger branch) (pure . Just) =<< Kushim.transact ledger (Kushim.lookup mark)
    -- those up to the mark were begun by an earlier run
    begun <- Kushim.transact ledger (foldMap (\ref -> Kushim.at ref >> openCalls) start)
    current <- onBranch ledger branch openCalls
    late' <- onBranch ledger branch unfinished
    let earlier =
            [attend 60 ref callID (resumed ref) | (ref, callID) <- Map.toList (Map.intersection current begun)]
                <> [stoppable ref (resumed ref) >>= answer True ref callID | (ref, callID) <- Map.toList late']
        beside action rest = withAsync action \attending -> link attending >> rest
    flip (foldr beside) earlier $ withStream (Kushim.followAfter ledger branch start (ofKind "call")) \stream ->
        let next =
                stream.next >>= mapM_ \entry -> case callIn entry <* linked ".request" entry of
                    Just Call{callID = CallID callID, tool = name, arguments} -> do
                        -- what is marked is never run again
                        Kushim.transact ledger (Kushim.mark mark entry.ref)
                        attend (patienceFor arguments) entry.ref callID (ran calls name entry.ref arguments) `beside` next
                    -- one that no request here had for an answer came with an imported past, where it was run
                    Nothing -> next
         in next
  where
    ran calls name ref arguments
        | name == tool.name = calls.run ref arguments
        | otherwise = pure (failure ("There is no tool " <> name <> "."))
    patienceFor = \case
        Object fields | KeyMap.lookup "later" fields == Just (Bool True) -> 2
        _ -> 60
    openCalls = lastRequest >>= foldMap (unanswered . (.ref))
    lost = failure "The agent stopped, or forked, while this ran, so its answer is lost. It may have done some or all of its work."

failure :: Text -> Answer
failure text = Answer{failed = True, fields = [], output = text}
