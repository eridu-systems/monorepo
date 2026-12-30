-- | Workers keep to the pace at which the accounts last: as many as have room go on, those that began first, and the others wait.
module Pace (keeping, isHeld) where

import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (when)
import Data.List (elemIndex)
import Data.Text (Text)
import Data.Time (NominalDiffTime, getCurrentTime)
import Facetious (ConnectionFailure)
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Fork (nameOf)
import Merkavah.Moment (sleep)
import Merkavah.Watch (Opening)
import Network.HTTP.Client (HttpException)
import System.Timeout (timeout)
import Tasks (Task (..), board, workedOn)
import Usage (Account, placesFor)

-- | Waits while it is held, which is asked again each time that this long has passed, and says so ('Merkavah.Model.before').
keeping :: NominalDiffTime -> IO Bool -> (Text -> IO ()) -> IO ()
keeping pause held say = do
    isHeldNow <- held
    when isHeldNow (say "the plan's pace" >> sleep pause >> keeping pause held say)

-- | Whether the worker of this name has to wait, as the accounts have no more room than those need that began before it. None has to if relayer or the board can't be asked.
isHeld :: IO [Account] -> Opening -> Text -> IO Bool
isHeld accounts open name = (or <$> timeout 30_000_000 asked) `catches` [Handler \(_ :: IOException) -> pure False, Handler \(_ :: HttpException) -> pure False, Handler \(_ :: ConnectionFailure) -> pure False, Handler \(_ :: Kushim.LedgerError) -> pure False]
  where
    asked = do
        places <- placesFor <$> getCurrentTime <*> accounts
        atWork <- open \shared -> onBranch shared board (workedOn <$> Kushim.query mempty)
        pure (any (>= places) (elemIndex name (map (nameOf . (.ref)) atWork)))
