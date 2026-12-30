-- | The process's standard output and error taken over. What a thread writes to them (a statement's @putStrLn@) goes to the sink of the statement that thread runs in, so that it doesn't land on the terminal that the host draws on, and statements of several windows that print at once each get their own. The two handles are given a device that looks up the writing thread's context ("Replumb.Internal.Session"), and the descriptors themselves are left alone. What a thread that has no statement writes goes to the stray sink of the session that took the streams over, or to the descriptors if it chose none. A statement that ends first has what it wrote flushed, so that it is its own.
module Replumb.Internal.ProcessOutput (
    capture,
) where

import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef qualified as IORef
import Foreign.Ptr (castPtr)
import GHC.IO.Buffer (newByteBuffer)
import GHC.IO.BufferedIO qualified as Buffered
import GHC.IO.Device qualified as Device
import GHC.IO.Handle.Internals qualified as Handle
import GHC.IO.Handle.Types qualified as Handle
import Replumb.Internal.Session qualified as Session
import System.IO qualified as IO
import System.Posix.IO qualified as Posix
import System.Posix.IO.ByteString qualified as Posix.Bytes
import System.Posix.Types (Fd)

data Attributed = Attributed Session.Stream (Session.Stream -> ByteString -> IO ())

instance Device.IODevice Attributed where
    ready _ _ _ = pure True
    close _ = pure ()
    isTerminal _ = pure False
    isSeekable _ = pure False
    devType _ = pure Device.Stream
    dup device = pure device
    dup2 device _ = pure device

instance Device.RawIO Attributed where
    read _ _ _ _ = pure 0
    readNonBlocking _ _ _ _ = pure Nothing
    write (Attributed stream route) pointer _ count = ByteString.packCStringLen (castPtr pointer, count) >>= route stream
    writeNonBlocking device pointer offset count = Device.write device pointer offset count >> pure count

instance Buffered.BufferedIO Attributed where
    newBuffer _ = newByteBuffer 8192
    fillReadBuffer = Buffered.readBuf
    fillReadBuffer0 = Buffered.readBufNonBlocking
    flushWriteBuffer = Buffered.writeBuf
    flushWriteBuffer0 = Buffered.writeBufNonBlocking

-- | Runs the action with the process's standard output and error taken over for the sessions' statements, and gives them back after. What no statement owns goes to the stray sink of the session, or the descriptors.
capture :: Session.Session -> IO a -> IO a
capture session action =
    Exception.bracket (traverse install [(IO.stdout, Session.Standard, Posix.stdOutput), (IO.stderr, Session.Error, Posix.stdError)]) sequence_ \_ -> action
  where
    install (handle, stream, descriptor) = do
        IO.hFlush handle
        encoding <- IO.hGetEncoding handle
        let target = contents handle
        new <- Handle.mkHandle (Attributed stream (route descriptor)) (handleName stream) Handle.WriteHandle False encoding IO.noNewlineTranslation Nothing Nothing
        replacement <- MVar.readMVar (contents new)
        previous <- MVar.swapMVar target replacement
        IO.hSetBuffering handle IO.LineBuffering
        pure (IO.hFlush handle >> Monad.void (MVar.swapMVar target previous))
    route descriptor stream bytes =
        Session.current >>= \case
            Just Session.Context{output = Just sink} -> sink.write stream bytes
            Just Session.Context{session = own} -> strayOf own descriptor stream bytes
            Nothing -> strayOf session descriptor stream bytes
    strayOf owner descriptor stream bytes =
        IORef.readIORef owner.stray >>= maybe (writeAll descriptor bytes) (\sink -> sink.write stream bytes)
    contents = \case
        Handle.FileHandle _ variable -> variable
        Handle.DuplexHandle _ _ variable -> variable
    handleName = \case
        Session.Standard -> "<stdout>"
        Session.Error -> "<stderr>"
        Session.Value -> "<stdout>"
    writeAll :: Fd -> ByteString -> IO ()
    writeAll descriptor bytes = Monad.unless (ByteString.null bytes) do
        written <- Posix.Bytes.fdWrite descriptor bytes
        writeAll descriptor (ByteString.drop (fromIntegral written) bytes)
