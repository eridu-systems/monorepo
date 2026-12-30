-- | What an agent is: things that run at once on a branch of a ledger, each of which watches it or the world, and appends to it.
module Merkavah.Agent (
    Agent (..),
    follow,
    wakeWhen,
    onBranch,
    awaitOn,
    appendAfter,
    whileAt,
    readerMark,
    beginning,
) where

import Control.Concurrent.Async (concurrently_, race_)
import Control.Monad (forever, when)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Kushim (Entry (..), Ledger, Mark (..), Mode (..), Ref, Transaction, Where, ofKind)
import Kushim qualified
import Kushim.Stream (Stream (..), withStream)
import Merkavah.Event (woken)

-- | Something that goes on for as long as the agent runs, given the ledger. Two joined with `<>` run at once, and one that throws ends them all: the agent goes on from its ledger when it is started again.
--
-- The parts of an agent are functions of the mark of the branch that they work on, and `<>` joins those too.
newtype Agent = Agent (Ledger -> IO ())

instance Semigroup Agent where
    Agent left <> Agent right = Agent \ledger -> concurrently_ (left ledger) (right ledger)

instance Monoid Agent where
    mempty = Agent \_ -> pure ()

-- | Handles each event on the branch that meets the condition, oldest first: the action makes of it a transaction, which commits together with the note that the event was handled. So an event that the agent was killed over is handled again, and none is answered twice. The name is this reader's own.
follow :: Text -> Where -> (Entry -> IO (Transaction RW ())) -> Mark -> Agent
follow reader condition handle branch = Agent \ledger -> do
    let mark = readerMark branch reader
    start <- Kushim.transact ledger (Kushim.lookup mark) >>= maybe (beginning ledger branch) (pure . Just)
    withStream (Kushim.followAfter ledger branch start condition) \stream -> forever do
        next <- stream.next
        mapM_ (\entry -> handle entry >>= \results -> Kushim.transact ledger (results >> Kushim.mark mark entry.ref)) next

-- | Reads the branch as it is now: queries see its events alone.
onBranch :: (Monoid a) => Ledger -> Mark -> Transaction RO a -> IO a
onBranch ledger branch reading = Kushim.transact ledger (Kushim.lookup branch >>= foldMap (\end -> Kushim.at end >> reading))

-- | Waits until what is looked for is on the branch, and gives it with where the branch ends. It is looked for again each time that the branch has moved.
awaitOn :: Ledger -> Mark -> Transaction RO (Maybe a) -> IO (Ref, a)
awaitOn ledger branch look = go Nothing
  where
    go seen = do
        (end, found) <- Kushim.transact ledger do
            end <- Kushim.lookup branch
            case end of
                Just ref | end /= seen -> Kushim.at ref >> (ref,) <$> look
                _ -> Kushim.retry
        maybe (go (Just end)) (pure . (end,)) found

-- | Appends to the branch if it still ends at the event, and says whether it did.
appendAfter :: Ledger -> Mark -> Ref -> Transaction RW () -> IO Bool
appendAfter ledger branch end appending = Kushim.transact ledger do
    still <- (== Just end) <$> Kushim.lookup branch
    still <$ when still appending

-- | Does the action, and stops it once the branch goes on from the event.
whileAt :: Ledger -> Mark -> Ref -> IO () -> IO ()
whileAt ledger branch end = race_ (Kushim.transact ledger (Kushim.lookup branch >>= \current -> when (current == Just end) Kushim.retry))

-- | How far a reader of the branch has come.
readerMark :: Mark -> Text -> Mark
readerMark (Mark name) reader = Mark (name <> "/" <> reader)

-- | Where the branch's own part begins, if it is a fork.
beginning :: Ledger -> Mark -> IO (Maybe Ref)
beginning ledger branch =
    Kushim.transact ledger do
        end <- Kushim.lookup branch
        case end of
            Nothing -> pure Nothing
            Just ref -> Kushim.at ref >> fmap (.ref) . listToMaybe <$> Kushim.query (Kushim.newest 1 (ofKind ".began"))

-- | Has the agent act on each event of the kind that passes the test, at once: it starts a turn, unless one is going on, which then takes it in.
wakeWhen :: Text -> (Entry -> Bool) -> Mark -> Agent
wakeWhen kind test branch = follow ("wake/" <> kind) (ofKind kind) (\entry -> pure (when (test entry) (() <$ Kushim.extend branch (woken entry.ref)))) branch
