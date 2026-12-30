-- | Brings an agent of Merkavah 2 over: its ledger, whose events are a line that becomes a branch, and its folds, which its state had.
module Merkavah.Import (importAgent, appending, UnknownLedger (..)) where

import Codec.CBOR.Term (Term)
import Codec.Serialise (Serialise, deserialiseOrFail)
import Control.Exception (Exception (..), throwIO)
import Control.Monad (forM, forM_, when)
import Data.Aeson (eitherDecodeStrictText)
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (foldlM)
import Data.Int (Int64)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, getTimeZone, utcToZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQLite
import GHC.Generics (Generic)
import Kushim (Entry (..), Event (..), Ledger, Mark, Ref, Where (..), ofKind)
import Kushim qualified
import Merkavah.Event (Covered (..), folded, known, result, timeOf)
import Merkavah.Import.Reading (Imported (..), eventFrom)
import Merkavah.Moment (Moment (..), now, shown)
import Merkavah.View (estimate)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Text.Read (readMaybe)

newtype UnknownLedger = UnknownLedger Int
    deriving (Eq, Show)

instance Exception UnknownLedger where
    displayException (UnknownLedger version) = "the ledger has version " <> show version <> " of Merkavah 2's schema, and not the last, 13: start the agent once"

-- | Appends the events of the ledger in a runtime's directory (@.merkavah@, or a copy of it) to the branch, and then its folds, and says how many of each. The directory is only read.
--
-- It goes on after the last event that the branch has from it, so it can be run again after it was stopped, or for what came since. The folds are written once.
importAgent :: FilePath -> Ledger -> Mark -> IO (Int, Int)
importAgent directory ledger branch = reading (directory </> "ledger.db") \source -> do
    versions <- SQLite.query_ source "PRAGMA user_version"
    mapM_ (\(Only version) -> when (version /= 13) (throwIO (UnknownLedger version))) versions
    done <- onBranch (Kushim.query (Kushim.newest 1 numbered))
    let continue !count open from =
            batchAfter source from >>= \case
                [] -> pure (count, open)
                events@(first : later) -> do
                    open' <- Kushim.transact ledger (foldlM (appending branch) open events)
                    continue (count + length events) open' (NonEmpty.last (first :| later)).number
    (events, unanswered) <- continue 0 Map.empty (fromMaybe 0 (listToMaybe done >>= numberOf))
    at <- now
    -- no API takes a call without a result
    Kushim.transact ledger (forM_ unanswered \(call, name) -> Kushim.extend branch (result call name at False True [] "Merkavah 2 has no answer to this. It may have done some or all of its work."))
    before <- onBranch (Kushim.query (Kushim.newest 1 (ofKind "folded")))
    stateful <- doesFileExist (directory </> "state.db")
    folds <- if null before && stateful then reading (directory </> "state.db") foldsOf else pure []
    places <- if null folds then pure Map.empty else placesFrom Map.empty Nothing
    written <- Kushim.transact ledger (foldlM (writeFold places folds) Map.empty (sortOn (\fold -> (fold.level, fold.first)) folds))
    pure (events, Map.size written)
  where
    onBranch :: Kushim.Transaction Kushim.RO [a] -> IO [a]
    onBranch asked = Kushim.transact ledger (Kushim.lookup branch >>= maybe (pure []) (\end -> Kushim.at end >> asked))
    -- A batch at a time, as all the events at once are gigabytes.
    placesFrom !places from =
        onBranch (Kushim.query (Kushim.oldest 500 (foldMap Kushim.since from <> numbered))) >>= \case
            [] -> pure places
            entries -> do
                let batch = Map.fromList [(number, found) | entry <- entries, Just number <- [numberOf entry], Just found <- [measured entry]]
                placesFrom (Map.union places batch) (Just (last entries).ref)
    -- A fold is left out if it covers no event that came over, or no fold.
    writeFold places folds written fold = case coveredBy of
        Nothing -> pure written
        Just (covers, from, to) -> do
            ref <- Kushim.extend branch (folded to fold.level covers (Just (shown from)) (Just (shown to)) Nothing fold.text)
            pure (Map.insert fold.number (ref, from, to) written)
      where
        coveredBy
            | fold.level == 1 = do
                let within = fst (Map.split (fold.last + 1) (snd (Map.split (fold.first - 1) places)))
                (first, from, _) <- snd <$> Map.lookupMin within
                (end, to, _) <- snd <$> Map.lookupMax within
                pure (Events{first, last = end, stretches = sum [weight | (_, _, weight) <- Map.elems within] :| []}, from, to)
            | otherwise = do
                children <- nonEmpty (mapMaybe ((`Map.lookup` written) . (.number)) (sortOn (.first) (filter ((== Just fold.number) . (.parent)) folds)))
                pure (Folds ((\(ref, _, _) -> ref) <$> children), minimum ((\(_, from, _) -> from) <$> children), maximum ((\(_, _, to) -> to) <$> children))

-- | Appends an imported event, given the calls that have no result yet, and gives those after it.
appending :: Mark -> Map Text (Ref, Text) -> Imported -> Kushim.Transaction Kushim.RW (Map Text (Ref, Text))
appending branch open this = do
    let (event, call) = eventFrom open this
    ref <- Kushim.extend branch event
    let unanswered = maybe id (\answered -> Map.filter ((/= answered) . Kushim.written . fst)) (Map.lookup ".call" event.header) open
    pure (maybe id (\name -> Map.insert name (ref, fromMaybe "" (Map.lookup ".id" event.header))) call unanswered)

numbered :: Where
numbered = Where "header ->> '$.\".number\"' IS NOT NULL" []

numberOf :: Entry -> Maybe Int64
numberOf entry = known ".number" entry >>= readMaybe . Text.unpack

-- | Where and when it is, and about how many tokens the model reads of it: nothing of the event itself, which can be large.
measured :: Entry -> Maybe (Ref, Moment, Int)
measured entry = (\at -> let !weight = estimate [entry] in (entry.ref, at, weight)) <$> timeOf entry

-- | The next events after the one of this number. One that was only to be recorded, and was given to the model with others after all, was deferred.
batchAfter :: SQLite.Connection -> Int64 -> IO [Imported]
batchAfter source from = do
    rows <- SQLite.query source "SELECT id, time, ref, kind, CASE WHEN handling = 'Drop' AND delivered IS NOT NULL THEN 'Defer' ELSE handling END, notice, body, payload FROM ledger_events LEFT JOIN ledger_deliveries ON delivered = id WHERE id > ? ORDER BY id LIMIT 500" (Only from)
    forM rows \(number, micros, shownAs, was, handling, notice, body, payload) -> do
        at <- momentOf micros
        Imported number at shownAs was handling notice <$> json number body <*> json number payload
  where
    json number = either (\why -> throwIO (userError ("event " <> show (number :: Int64) <> " isn't JSON: " <> why))) pure . eitherDecodeStrictText

-- | Microseconds since 1970, as the clock here had it then.
momentOf :: Int64 -> IO Moment
momentOf micros = do
    let time = addUTCTime (fromIntegral micros / 1_000_000) (posixSecondsToUTCTime 0) :: UTCTime
    zone <- getTimeZone time
    pure (Moment (utcToZonedTime zone time))

reading :: FilePath -> (SQLite.Connection -> IO a) -> IO a
reading path use = SQLite.withConnection path \source -> SQLite.execute_ source "PRAGMA query_only = ON" >> use source

foldsOf :: SQLite.Connection -> IO [Fold]
foldsOf state =
    SQLite.query_ state "SELECT value FROM state_log WHERE key = 'memory/folds' " >>= \case
        Only bytes : _ -> either throwIO (\Table{folds} -> pure (Map.elems folds)) (deserialiseOrFail (Lazy.fromStrict bytes))
        [] -> pure []

-- | The value of the state's key @memory/folds@.
data Table = Table {next :: Int64, folds :: Map Int64 Fold}
    deriving stock (Generic)
    deriving anyclass (Serialise)

data Fold = Fold {number :: Int64, level :: Int, first, last :: Int64, parent :: Maybe Int64, text :: Text, producer :: Term}
    deriving stock (Generic)
    deriving anyclass (Serialise)
