-- | A ledger as someone outside of its agents sees it, here or on another machine: values that are kept up to date, and say so when they can't be.
--
-- > watchBranch (withOwnLedger "@barn") "nammu" mempty \branch -> do
-- >     Watched{latest, behind} <- atomically branch
module Merkavah.Watch (
    Opening,
    Watched (..),
    watchBranch,
    watchAgents,
) where

import Codec.Serialise (Serialise)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Control.Monad (forever, unless, void)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (diffUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import Kushim (Entry (..), Ledger, Mark (..), Ref (..), SQLData (SQLText), Where (..))
import Kushim qualified
import Merkavah.Standing (Standing, standing)

-- | Opens a ledger for as long as an action runs, as 'Merkavah.Run.withOwnLedger' does. It is opened again after a failure.
type Opening = forall result. (Ledger -> IO result) -> IO result

-- | What is known, and why it may be out of date, as while the ledger can't be reached.
data Watched value = Watched {latest :: value, behind :: Maybe Text}
    deriving (Eq, Show, Functor, Generic, Serialise)

-- | The events of a branch that meet the condition, oldest first. The newest are there first, and those before them soon after. If the branch is moved back, they are those that it has then.
watchBranch :: Opening -> Mark -> Where -> (STM (Watched (Seq Entry)) -> IO result) -> IO result
watchBranch open branch condition action = watching open (Nothing, Empty) follow (action . fmap (fmap snd))
  where
    follow ledger state = withAsync (fill ledger state 400) \filling -> link filling >> continue ledger state
    continue ledger state = do
        seen <- fst . (.latest) <$> readTVarIO state
        (goesOn, end, found) <- Kushim.transact ledger do
            end <- Kushim.lookup branch >>= maybe Kushim.retry pure
            if Just end == seen then Kushim.retry else Kushim.at end
            goesOn <- maybe (pure False) (\(Ref ref) -> not . null <$> Kushim.query (Where "ref = ?" [SQLText ref])) seen
            (goesOn,end,) . Seq.fromList <$> Kushim.query (if goesOn then foldMap Kushim.since seen <> condition else Kushim.newest 200 condition)
        learn state (\(_, entries) -> (Just end, if goesOn then entries <> found else found))
        if goesOn then continue ledger state else follow ledger state
    -- ever more at a time, so that who watches is told of few changes
    fill ledger state several =
        snd . (.latest) <$> readTVarIO state >>= \case
            first :<| _ | Just before <- first.parent -> do
                older <- Kushim.transact ledger (Kushim.at before >> Kushim.query (Kushim.newest several condition))
                unless (null older) do
                    learn state \(end, entries) -> (end, if fmap (.ref) (Seq.lookup 0 entries) == Just first.ref then Seq.fromList older <> entries else entries)
                    fill ledger state (several * 2)
            _ -> pure ()

-- | Every agent of the ledger, by its branch, but for those that have ended.
watchAgents :: Opening -> (STM (Watched (Map Mark Standing)) -> IO result) -> IO result
watchAgents open action = watching open Map.empty follow (action . fmap (fmap (Map.mapMaybe snd)))
  where
    follow ledger state = forever do
        before <- (.latest) <$> readTVarIO state
        after <- Kushim.transact ledger do
            -- a reader's mark is no branch
            ends <- Map.filterWithKey (\mark _ -> not (Text.elem '/' mark.name)) <$> Kushim.marks
            if ends == Map.map fst before then Kushim.retry else pure ends
        let names = Set.map (.name) (Map.keysSet after)
            moved = Map.differenceWith (\end (known, _) -> if end == known then Nothing else Just end) after before
        found <- traverse (\end -> (end,) <$> Kushim.transact ledger (standing (`Set.member` names) end)) moved
        learn state (\known -> Map.intersectionWith (\_ stands -> stands) after (found <> known))

learn :: TVar (Watched value) -> (value -> value) -> IO ()
learn state change = atomically (modifyTVar' state \now -> Watched{latest = change now.latest, behind = Nothing})

-- | Runs the action while something keeps a value up to date, which goes on from what is known whenever it fails, half a minute later at most.
watching :: Opening -> value -> (Ledger -> TVar (Watched value) -> IO ()) -> (STM (Watched value) -> IO result) -> IO result
watching open unknown keep action = do
    state <- newTVarIO Watched{latest = unknown, behind = Nothing}
    let trying pause = do
            began <- getCurrentTime
            -- that it can be reached shows before there is anything new
            try @SomeException (open \ledger -> void (Kushim.transact ledger (Kushim.lookup "main")) >> learn state id >> keep ledger state) >>= \case
                Right () -> pure ()
                Left why
                    | Just stopped <- fromException @SomeAsyncException why -> throwIO stopped
                    | otherwise -> do
                        atomically (modifyTVar' state \now -> now{behind = Just (Text.pack (displayException why))})
                        threadDelay (pause * 1_000_000)
                        lasted <- (`diffUTCTime` began) <$> getCurrentTime
                        trying (if lasted > 60 then 1 else min 30 (pause * 2))
    withAsync (trying 1) \keeping -> link keeping >> action (readTVar state)
