-- | The pages that a window has been at. Each keeps its state, and its world goes on while the window is there.
module Hekhal.Internal.Running (
    Page (..),
    World (..),
    Presence (..),
    whenever,
    whileAttended,
    Running,
    running,
    Told (..),
    living,
    make,
    altering,
    Now,
    now,
    someOf,
    altered,
    valueIn,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (STM, TVar, atomically, check, newTVarIO, orElse, readTVar, readTVarIO, registerDelay, stateTVar)
import Control.Exception qualified as Exception
import Control.Monad (forever, when)
import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Tuple (swap)
import Hekhal.Internal.Body (Some (..), Widget)
import Hekhal.Internal.Place (Change, Did (..), Place, changed, made, place)
import Hekhal.Internal.State (Path, State, View, valueAt, viewed)

-- | A page is its state, which it shows as the 'Widget' of the state's place, and a world, which begins when a window first comes to the page and goes on as long as that is open. What people do to the state is there again when hk is, and the rest is the world's to say again.
data Page = forall state. (State state, Widget (Place state)) => Page {start :: state, world :: World state -> IO ()}

-- | A page's state as what goes on outside of the page has it, whether somebody is at the page, and since when nobody had been.
--
-- What came in the world of something that was asked of it is linked to by its name there.
data World state = World {state :: STM state, change :: (Place state -> Change) -> IO (), linked :: Text -> IO (), presence :: STM Presence, since :: UTCTime}

-- | Whether somebody is at a page, or sees it beside the one they are at.
data Presence = Away | Nearby | Present
    deriving (Eq, Show)

-- | What goes on only while somebody sees the page, and for ten seconds more, so that what is said there is sent. It is told for how long nobody had been there.
whileAttended :: World state -> (NominalDiffTime -> IO ()) -> IO nothing
whileAttended here act = go here.since
  where
    go left = do
        atomically (here.presence >>= check . (/= Away))
        away <- (`diffUTCTime` left) <$> getCurrentTime
        race_ (act away >> forever (threadDelay maxBound)) gone
        getCurrentTime >>= go
    gone = do
        atomically (here.presence >>= check . (== Away))
        isBack <- registerDelay 10_000_000 >>= \isOver -> atomically ((True <$ (here.presence >>= check . (/= Away))) `orElse` (False <$ (readTVar isOver >>= check)))
        when isBack gone

-- | Does something with a value as it is now, and again whenever it has changed.
whenever :: (Eq value) => STM value -> (value -> IO ()) -> IO nothing
whenever current act = go Nothing
  where
    go before = do
        value <- atomically (current >>= \value -> value <$ check (Just value /= before))
        act value
        go (Just value)

data Running = forall state. (State state, Widget (Place state)) => Running {held :: TVar state, world :: World state -> IO ()}

-- | A page with what people have changed of its state.
running :: View -> Page -> IO Running
running view Page{start, world} = (\held -> Running{held, world}) <$> newTVarIO (viewed view start)

-- | A page has changed, and what is at these places is to be kept.
data Told = Changed [Path] | Linked Text | Failed Exception.SomeException

-- | The page's world, from when somebody first is at the page. One that has failed begins again when somebody comes back.
living :: (Told -> IO ()) -> STM Presence -> UTCTime -> Running -> IO ()
living tell presence since page@Running{held, world} = do
    atomically (presence >>= check . (/= Away))
    Exception.catch (world World{state = readTVar held, change, linked = tell . Linked, presence, since} >> forever (threadDelay maxBound)) \why -> case Exception.fromException why of
        Just stopped -> Exception.throwIO (stopped :: Exception.SomeAsyncException)
        Nothing -> tell (Failed why)
    atomically (presence >>= check . (== Away))
    left <- getCurrentTime
    living tell presence left page
  where
    change changing = atomically (stateTVar held (\state -> swap (made (changing (place state)) state))) >>= tell . Changed . (.asks)

make :: Change -> Running -> IO Did
make change Running{held} = atomically (stateTVar held (swap . made change))

altering :: (forall state. (State state) => state -> state) -> Running -> IO ()
altering alter Running{held} = atomically (stateTVar held (\state -> ((), alter state)))

-- | A state as it is by now.
data Now = forall state. (State state, Widget (Place state)) => Now state

now :: Running -> IO Now
now Running{held} = Now <$> readTVarIO held

someOf :: Now -> Some
someOf (Now state) = Some (place state)

altered :: Change -> Now -> Now
altered change (Now state) = Now (changed change state)

valueIn :: Now -> Path -> Maybe Value
valueIn (Now state) = valueAt state
