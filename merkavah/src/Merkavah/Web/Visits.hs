-- | Sites that are read as one person reads them, however many ask: a page at a time, a pause between two, and no page twice within the hour.
module Merkavah.Web.Visits (
    Visits,
    newVisits,
    Pace (..),
    unhurried,
    visit,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.MVar (MVar)
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.IORef (IORef)
import Data.IORef qualified as IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import Merkavah.Web.Rendered (Rendered)
import Merkavah.Web.URL (URL)
import System.Timeout qualified as Timeout

-- | Whose turn it is, with when the last page was done; and the pages worth keeping, with when.
data Visits = Visits {turn :: MVar Double, kept :: IORef (Map URL (Double, Rendered))}

newVisits :: IO Visits
newVisits = Visits <$> MVar.newMVar (-1 / 0) <*> IORef.newIORef Map.empty

-- | In seconds: how long from one page to the next, how long a page is kept, and how long to wait for a turn.
data Pace = Pace {pause :: Double, keep :: Double, patience :: Double}

unhurried :: Pace
unhurried = Pace{pause = 5, keep = 3600, patience = 60}

-- | The page of the URL, kept or by the action, and then kept if it is worth it.
visit :: Pace -> Visits -> (Rendered -> Bool) -> (URL -> IO (Either Text Rendered)) -> URL -> IO (Either Text Rendered)
visit pace visits worthKeeping draw url = known >>= maybe inTurn (pure . Right)
  where
    known = do
        now <- getMonotonicTime
        fmap snd . Map.lookup url <$> IORef.atomicModifyIORef' visits.kept ((\pages -> (pages, pages)) . Map.filter ((> now - pace.keep) . fst))
    inTurn = Exception.mask \restore ->
        Timeout.timeout (ceiling (pace.patience * 1_000_000)) (MVar.takeMVar visits.turn) >>= \case
            Nothing -> pure (Left "others are reading this site, a page at a time: ask again in a minute")
            Just before -> (restore (known >>= maybe (drawn before) (pure . (,before) . Right)) `Exception.onException` done before) >>= \(page, end) -> page <$ done end
    done = MVar.putMVar visits.turn
    drawn before = do
        start <- getMonotonicTime
        Monad.when (start < before + pace.pause) (Concurrent.threadDelay (ceiling ((before + pace.pause - start) * 1_000_000)))
        page <- draw url
        end <- getMonotonicTime
        case page of
            Right rendered | worthKeeping rendered -> IORef.atomicModifyIORef' visits.kept ((,()) . Map.insert url (end, rendered))
            _ -> pure ()
        pure (page, end)
