-- | What a statement writes, for any number of readers, each of which has all of it. It is kept in a file without a name, so that a statement never waits for a reader, however much it writes, and the file goes with the last that refers to it.
module Replumb.Internal.Log (Log, open, append, finish, source) where

import Codec.Serialise (Serialise)
import Codec.Serialise qualified as Serialise
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Monad (unless)
import Data.Binary qualified as Binary
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Kushim.Stream (Source (..), Stream (..))
import System.Directory (removeFile)
import System.IO (Handle, SeekMode (AbsoluteSeek), hSeek)
import System.IO.Temp qualified as Temp

data Log a = Log {file :: MVar Handle, written :: TVar Written}

data Written = Written {bytes :: Integer, finished :: Bool}

-- | A new one, whose file is made in the directory.
open :: FilePath -> IO (Log a)
open directory = do
    (path, handle) <- Temp.openBinaryTempFile directory "output"
    removeFile path
    Log <$> newMVar handle <*> newTVarIO Written{bytes = 0, finished = False}

-- | Adds the value, unless the log is finished.
append :: (Serialise a) => Log a -> a -> IO ()
append log' value = withMVar log'.file \handle -> do
    now <- readTVarIO log'.written
    unless now.finished do
        let encoded = Lazy.toStrict (Serialise.serialise value)
        hSeek handle AbsoluteSeek now.bytes
        ByteString.hPut handle (Lazy.toStrict (Binary.encode (ByteString.length encoded)) <> encoded)
        atomically (modifyTVar' log'.written \before -> before{bytes = before.bytes + fromIntegral (sizeLength + ByteString.length encoded)})

-- As "Data.Binary" writes an 'Int'.
sizeLength :: Int
sizeLength = 8

-- | Nothing is added any more, and streams of it end.
finish :: Log a -> IO ()
finish log' = withMVar log'.file \_ -> atomically (modifyTVar' log'.written \now -> now{finished = True})

-- | All that is in it, and what is added.
source :: (Serialise a) => Log a -> Source a
source log' = Source \consume -> do
    position <- newIORef 0
    consume
        Stream
            { next = do
                at <- readIORef position
                more <- atomically (readTVar log'.written >>= \now -> check (now.bytes > at || now.finished) >> pure (now.bytes > at))
                if not more
                    then pure Nothing
                    else withMVar log'.file \handle -> do
                        hSeek handle AbsoluteSeek at
                        size <- Binary.decode . Lazy.fromStrict <$> ByteString.hGet handle sizeLength
                        encoded <- ByteString.hGet handle size
                        atomicModifyIORef' position (\_ -> (at + fromIntegral (sizeLength + size), ()))
                        pure (Just (Serialise.deserialise (Lazy.fromStrict encoded)))
            }
