{-# LANGUAGE Trustworthy #-}

-- | Code beside a host's statements, in threads the host holds.
module Replumb.Async (
    Future,
    fromAsync,
    Lifecycle (..),
    await,
    cancel,
    poll,
    link,
    Crash (..),
    superviseReporting,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.IO.Unlift qualified as MonadUnliftIO
import Data.Time qualified as Time
import Replumb.Exception qualified as Exception
import Replumb.Internal.Session qualified as Session

-- | An action running in the background, which 'await' waits for and 'cancel' stops.
newtype Future result = Future (Async.Async result)

-- | For a host that runs its background actions with the @async@ package.
fromAsync :: Async.Async result -> Future result
fromAsync = Future

-- | A host's monad, as far as code that runs beside its statements needs.
class (MonadUnliftIO.MonadUnliftIO m) => Lifecycle m where
    -- | Runs the action in a thread the host holds, which the host's code ending cancels.
    async :: m result -> m (Future result)

-- | Code in 'IO' has nothing that ends but the process.
instance Lifecycle IO where
    async action = Session.current >>= \context -> Future <$> Async.async (Session.inheriting context action)

-- | The action's result, or its exception.
await :: (MonadIO.MonadIO m) => Future result -> m result
await (Future running) = MonadIO.liftIO (Async.wait running)

-- | Stops the action, and what it runs, as a command is.
cancel :: (MonadIO.MonadIO m) => Future result -> m ()
cancel (Future running) = MonadIO.liftIO (Async.cancel running)

-- | Nothing while the action runs, then what it returned or threw.
poll :: (MonadIO.MonadIO m) => Future result -> m (Maybe (Either Exception.SomeException result))
poll (Future running) = MonadIO.liftIO (Async.poll running)

-- | Throws what the action throws to the thread that calls this, as soon as it does.
link :: (MonadIO.MonadIO m) => Future result -> m ()
link (Future running) = MonadIO.liftIO (Async.link running)

-- | A supervised action threw, and runs again after the delay.
data Crash = Crash {exception :: Exception.SomeException, delay :: Time.NominalDiffTime}

-- | Runs the action, and again after each crash, once it has been reported and after a delay that doubles up to a minute, until it returns. @async (superviseReporting …)@ runs it in the background.
superviseReporting :: (Lifecycle m) => (Crash -> m ()) -> m () -> m ()
superviseReporting report action = MonadUnliftIO.withRunInIO \run -> rerun (run . report) (run action)

rerun :: (Crash -> IO ()) -> IO () -> IO ()
rerun report action = attempt (0 :: Int)
  where
    attempt failures = do
        started <- Time.getCurrentTime
        Exception.trySynchronous action >>= \case
            Right () -> pure ()
            Left exception -> do
                ran <- (`Time.diffUTCTime` started) <$> Time.getCurrentTime
                let earlier = if ran >= 60 then 0 else failures
                    delay = min 60 (0.1 * 2 ^ min earlier 30)
                report Crash{exception, delay}
                Concurrent.threadDelay (round (delay * 1000000))
                attempt (earlier + 1)
