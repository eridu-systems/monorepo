-- | Values that are pulled one at a time as they come, from a source that is open only while it is read.
--
-- `fmap` maps over a `Source`. Meant to be imported qualified, as @Stream@.
module Kushim.Stream (Stream (..), Source (..), withStream, filter, merge, timeout) where

import Control.Concurrent.Async (waitBothSTM, waitSTM, withAsync)
import Control.Concurrent.STM (STM, TMVar, atomically, check, newEmptyTMVarIO, orElse, putTMVar, readTVar, registerDelay, takeTMVar)
import Data.Time (NominalDiffTime)
import Prelude hiding (filter)

-- | An open source. `next` waits for the next value, and gives `Nothing` once there are no more.
newtype Stream a = Stream {next :: IO (Maybe a)}
    deriving (Functor)

-- | Where a stream comes from: a function that opens it, runs a consumer on it, and closes it when the consumer returns or throws.
newtype Source a = Source (forall b. (Stream a -> IO b) -> IO b)

instance Functor Source where
    fmap change source = Source \consume -> withStream source (consume . fmap change)

-- | Runs the consumer on the source's stream, which is closed when it ends.
withStream :: Source a -> (Stream a -> IO b) -> IO b
withStream (Source open) = open

-- | The values that pass the test.
filter :: (a -> Bool) -> Source a -> Source a
filter test source = Source \consume -> withStream source \stream ->
    let next =
            stream.next >>= \case
                Just value | not (test value) -> next
                result -> pure result
     in consume Stream{next}

-- | The values of both sources as they come, until both have ended. Each is read one value ahead.
merge :: Source a -> Source a -> Source a
merge left right = Source \consume -> do
    slot <- newEmptyTMVarIO
    withAsync (fill slot left) \leftFilling -> withAsync (fill slot right) \rightFilling ->
        consume Stream{next = atomically (takeOr slot (waitBothSTM leftFilling rightFilling))}

-- | The values of the source, and a `Nothing` whenever `next` has waited this long for one. The wait loses no value: one that comes later is what a later `next` gives. The source is read one value ahead.
timeout :: NominalDiffTime -> Source a -> Source (Maybe a)
timeout limit source = Source \consume -> do
    slot <- newEmptyTMVarIO
    withAsync (fill slot source) \filling ->
        consume
            Stream
                { next = do
                    expired <- registerDelay (ceiling (limit * 1000000))
                    atomically ((fmap Just <$> takeOr slot (waitSTM filling)) `orElse` (Just Nothing <$ (readTVar expired >>= check)))
                }

fill :: TMVar a -> Source a -> IO ()
fill slot source = withStream source \stream ->
    let continue = stream.next >>= mapM_ (\value -> atomically (putTMVar slot value) >> continue)
     in continue

-- | The value in the slot, or `Nothing` once what fills it has ended; throws what that threw.
takeOr :: TMVar a -> STM ended -> STM (Maybe a)
takeOr slot ended = (Just <$> takeTMVar slot) `orElse` (Nothing <$ ended)
