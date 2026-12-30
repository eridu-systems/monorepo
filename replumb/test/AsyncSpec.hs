-- | Tests of "Replumb.Async".
module AsyncSpec (tests) where

import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.IORef qualified as IORef
import Replumb.Async
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of the async.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "async and supervise"
        [ HUnit.testCase "await gives an action's result, or rethrows its exception" do
            async (pure (3 :: Int)) >>= await >>= (@?= 3)
            Exception.try @Exception.IOException (async (Exception.throwIO (userError "boom") :: IO ()) >>= await) >>= either (const (pure ())) (const (HUnit.assertFailure "no exception"))
        , HUnit.testCase "poll gives nothing while the action runs, then its result or exception" do
            release <- STM.newEmptyTMVarIO
            running <- async (STM.atomically (STM.takeTMVar release) >> pure (4 :: Int))
            poll running >>= maybe (pure ()) (const (HUnit.assertFailure "finished early"))
            STM.atomically (STM.putTMVar release ())
            await running >>= (@?= 4)
            poll running >>= maybe (HUnit.assertFailure "still running") (either (const (HUnit.assertFailure "threw")) (@?= 4))
        , HUnit.testCase "a supervised action's crashes are reported, with a delay that doubles, and it runs again" do
            attempts <- STM.newTVarIO (0 :: Int)
            reported <- IORef.newIORef []
            supervised <- async $ superviseReporting (\crash -> IORef.modifyIORef reported (crash.delay :)) do
                attempt <- STM.atomically (STM.stateTVar attempts \count -> (count + 1, count + 1))
                Monad.when (attempt < 4) (Exception.throwIO (userError ("boom " <> show attempt)))
            await supervised
            STM.readTVarIO attempts >>= (@?= 4)
            reverse <$> IORef.readIORef reported >>= (@?= [0.1, 0.2, 0.4])
        , HUnit.testCase "cancel stops a supervised action" do
            supervised <- async $ superviseReporting (const (pure ())) (Monad.forever (Exception.throwIO (userError "again")))
            cancel supervised
            Exception.try @Exception.SomeException (await supervised) >>= either (const (pure ())) (const (HUnit.assertFailure "ended normally"))
        ]
