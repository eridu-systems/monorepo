-- | Keeping a model's prompt cache warm while an agent rests, as ski rental: for as long as that has cost less than writing the context anew. So it never costs more than twice what knowing when the agent next wakes would.
module Merkavah.KeepWarm (keepWarm, keepWarmAt, worthwhile) where

import Control.Exception (displayException, try)
import Control.Monad (forever, guard, void)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Time (addUTCTime, getCurrentTime)
import Kushim (Entry (..), Event, Mark, Mode (..), Ref, Transaction, ofKind, written)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Conversation (requestOf)
import Merkavah.Event hiding (asked, failed)
import Merkavah.Inference (InferenceFailed, Request (..), Response (..), Usage (..), askedToWait, infer)
import Merkavah.Inference.Metadata (CachePricing (..), Metadata (cachePricing))
import Merkavah.Inference.Metadata.Lookup (metadataOf, newLookup, openRouterURL)
import Merkavah.Model (Model (..))
import Merkavah.Moment (Moment, instant, now, sleep, sleepUntil)
import Merkavah.Projection (Session (..), lastRequest, previousRequest)
import System.IO (hPutStrLn, stderr)

-- | The request was sent again at the time, only for the cache.
refreshed :: Ref -> Moment -> Usage -> Event
refreshed request' at usage = newEvent ".refreshed" ((".request", written request') : usageIn usage <> timed at) ""

-- | Sends the last request again, for one token of an answer, each time that nine tenths of the cache's life are past, while it is 'worthwhile' at the prices that OpenRouter's list has. A model that it has no prices of isn't kept warm.
keepWarm :: Model -> Mark -> Agent
keepWarm model branch = Agent \ledger -> do
    source <- newLookup openRouterURL
    let priced =
            metadataOf source model.endpoint model.name >>= \metadata -> case metadata.cachePricing of
                Nothing -> sleep 3600 >> priced
                Just pricing -> let Agent start = keepWarmAt pricing model branch in start ledger
    priced

-- | 'keepWarm' at these prices.
keepWarmAt :: CachePricing -> Model -> Mark -> Agent
keepWarmAt pricing model branch = Agent \ledger -> forever do
    (end, used) <- awaitOn ledger branch (lastUse pricing)
    whileAt ledger branch end do
        sleepUntil (addUTCTime (0.9 * model.cached) (instant used))
        time <- getCurrentTime
        if time >= addUTCTime model.cached (instant used)
            then forever (sleep 3600)
            else refresh ledger
  where
    refresh ledger =
        onBranch ledger branch (foldMap pure <$> previousRequest) >>= mapM_ @[] \session -> do
            at <- now
            try (requestOf model ledger branch session >>= \asking -> infer asking{maxOutput = Just 1}) >>= \case
                Right Response{usage = Just usage} -> void (Kushim.transact ledger (Kushim.extend branch (refreshed session.last at usage)))
                Right _ -> sleep 60
                Left failed -> do
                    hPutStrLn stderr ("the cache wasn't refreshed: " <> displayException @InferenceFailed failed)
                    sleep (max 60 (fromMaybe 0 (askedToWait failed)))

-- | When the cache was last read, if it is there to be kept.
lastUse :: CachePricing -> Transaction RO (Maybe Moment)
lastUse pricing =
    lastRequest >>= \case
        Nothing -> pure Nothing
        Just sent -> do
            ends <- Kushim.query (Kushim.links ".request" sent.ref <> ofKind ".answered")
            refreshes <- Kushim.query (Kushim.links ".request" sent.ref <> ofKind ".refreshed")
            pure do
                usage <- listToMaybe (mapMaybe usageOf ends)
                guard (worthwhile pricing usage (mapMaybe usageOf refreshes))
                Just (maximum (mapMaybe timeOf (sent : refreshes)))

-- | Whether to refresh once more, by what the request used and each refresh since. One that found the cache gone has written it anew, so what was spent before it is forgotten; a second one says that this cache can't be kept.
worthwhile :: CachePricing -> Usage -> [Usage] -> Bool
worthwhile pricing asked refreshes = length (filter missed refreshes) < 2 && foldl spend 0 refreshes < pricing.writeMultiplier * fromIntegral held
  where
    held = asked.cacheRead + asked.cacheWrite
    -- far more than the end of a request that is never cached
    missed usage = held - usage.cacheRead >= max 20_000 (held `div` 10)
    spend spent usage
        | missed usage = 0
        | otherwise = spent + fromIntegral usage.input + pricing.writeMultiplier * fromIntegral usage.cacheWrite + pricing.readMultiplier * fromIntegral usage.cacheRead
