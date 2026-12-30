-- | Answers' compression, undone piece by piece.
module Decoding (Sink, decoding) where

import Codec.Compression.Brotli qualified as Brotli
import Control.Exception (Exception, throwIO)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Streaming.Zlib (PopperRes (..), WindowBits (..), feedInflate, flushInflate, getUnusedInflate, initInflate, isCompleteInflate)

-- | Takes the pieces of a body, and "" at its end.
type Sink = ByteString -> IO ()

data Undecodable = Undecodable
    deriving (Show, Exception)

-- | What takes a body in this encoding, for what takes it plain. Sites are asked for no other encodings.
decoding :: ByteString -> Maybe (Sink -> IO Sink)
decoding = \case
    "identity" -> Just pure
    "gzip" -> Just gunzip
    "br" -> Just unbrotli
    _ -> Nothing

-- | A body may be several streams, one after another.
gunzip :: Sink -> IO Sink
gunzip sink = do
    current <- newIORef =<< start
    let decode "" = pure ()
        decode chunk = do
            inflate <- readIORef current
            feedInflate inflate chunk >>= drain
            flushInflate inflate >>= some sink
            complete <- isCompleteInflate inflate
            when complete do
                rest <- getUnusedInflate inflate
                writeIORef current =<< start
                decode rest
    pure \chunk -> if ByteString.null chunk then sink "" else decode chunk
  where
    start = initInflate (WindowBits 31)
    drain pop =
        pop >>= \case
            PRNext piece -> some sink piece >> drain pop
            PRDone -> pure ()
            PRError _ -> throwIO Undecodable

-- | A piece that isn't the end.
some :: Sink -> Sink
some sink piece = unless (ByteString.null piece) (sink piece)

unbrotli :: Sink -> IO Sink
unbrotli sink = do
    current <- newIORef =<< Brotli.decompressIO Brotli.defaultDecompressParams
    let run = \case
            Brotli.DecompressOutputAvailable piece next -> some sink piece >> next >>= run
            Brotli.DecompressStreamError _ -> throwIO Undecodable
            waiting -> writeIORef current waiting
        decode chunk =
            readIORef current >>= \case
                Brotli.DecompressInputRequired next -> next chunk >>= run
                _ -> throwIO Undecodable
    pure \chunk -> if ByteString.null chunk then sink "" else decode chunk
