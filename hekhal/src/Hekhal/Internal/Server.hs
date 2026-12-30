-- | A program's server: one process for all the windows of one build of the program. It has loaded the program's RC module and accepts clients ("Hekhal.Internal.Client") on its socket, serving each in a thread of its own, so that a window opens as soon as it is asked for; the windows share the process's interpreter, each with a session of its own. A newer server of the program retires it (`claim`), and it ends with its last window. A systemd socket unit starts the server as a service, which ending ends every window; with no unit the first client starts the server on the socket, handing it the listening socket as a socket-activated service gets it (so that clients that come while it starts wait in the socket's queue, and a systemd socket unit can start it as well).
module Hekhal.Internal.Server (
    listener,
    claim,
    serve,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar (newEmptyMVar, newMVar, takeMVar, tryPutMVar, withMVar)
import Control.Concurrent.STM (STM, atomically, check, modifyTVar', newTQueueIO, newTVarIO, readTQueue, readTVar, writeTQueue, writeTVar)
import Control.Exception (IOException, finally)
import Control.Exception qualified as Exception
import Control.Monad (forever, void, when)
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Terminal.Link (Incoming (..), Link (..))
import Hekhal.Internal.Wire (Greeting (..), ToClient (..), ToServer (..))
import Hekhal.Internal.Wire qualified as Wire
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Replumb.Exception (trySynchronous)
import System.Directory (renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FSNotify qualified as FSNotify
import System.FilePath (takeDirectory)
import System.Posix.IO qualified as Posix
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd (..))

-- | The socket the server was started with, as a service gets its socket: the first one passed on, made non-blocking: a socket unit's is not, and an accept that blocks the thread stops the runtime's other threads. Nothing if it wasn't started so.
listener :: IO (Maybe Socket)
listener =
    lookupEnv "LISTEN_FDS" >>= \case
        Just "1" -> Posix.setFdOption (Fd 3) Posix.NonBlockingRead True >> Just <$> Socket.mkSocket 3
        _ -> pure Nothing

-- | Makes this server the newest of its program, by writing its process into the file, and gives the retirement that `serve` takes: it retries until another server has written itself there.
claim :: FilePath -> IO (STM ())
claim newest = do
    me <- Text.pack . show <$> getProcessID
    superseded <- newTVarIO False
    let written = newest <> "." <> Text.unpack me
        look = Text.IO.readFile newest >>= \claimed -> when (claimed /= me) (atomically (writeTVar superseded True))
    Text.IO.writeFile written me
    renameFile written newest
    -- watched only once the file is this server's: before, it names the server this one supersedes
    manager <- FSNotify.startManager
    _ <- FSNotify.watchDir manager (takeDirectory newest) (const True) (const look)
    look
    pure (readTVar superseded >>= check)

-- | Accepts clients and runs the session on each one's terminal in a thread of its own until it ends, and tells the client how: what went wrong in it, if anything, is the client's to be told. What a session throws ends only that session. Once the server is retired (`retired` no longer retries), it returns as soon as no window is open.
serve :: STM () -> Socket -> (Link -> IO ()) -> IO ()
serve retired listening session = do
    windows <- newTVarIO (0 :: Int)
    let accepting = forever do
            (connection, _) <- Socket.accept listening
            atomically (modifyTVar' windows (+ 1))
            void (forkIO (window connection `finally` (Socket.close connection >> atomically (modifyTVar' windows (subtract 1)))))
    Async.race_ accepting (atomically (retired >> readTVar windows >>= check . (== 0))) `finally` Socket.close listening
  where
    window connection =
        Exception.try @IOException (Wire.receive connection) >>= \case
            Right (Just (Greet greeting)) -> run connection greeting
            _ -> pure ()
    run connection greeting = do
        incoming <- newTQueueIO
        sending <- newMVar ()
        handedOver <- newEmptyMVar
        away <- newIORef False
        passing <- newMVar False
        closed <- newTVarIO False
        let say message = withMVar sending \() -> Wire.send connection message
            link =
                Link
                    { size = greeting.size
                    , trueColor = greeting.trueColor
                    , directory = greeting.directory
                    , environment = greeting.environment
                    , passing
                    , closing = readTVar closed >>= check
                    , receive = atomically (readTQueue incoming)
                    , send = \output -> withMVar sending \() -> readIORef away >>= \gone -> when (not gone) (Wire.send connection (Output (LazyByteString.toStrict (toLazyByteString output))))
                    , handOver = \command -> do
                        withMVar sending \() -> writeIORef away True >> Wire.send connection (Handover command)
                        answer <- takeMVar handedOver `finally` withMVar sending (\() -> writeIORef away False)
                        atomically (writeTQueue incoming Returned)
                        either (ioError . userError . Text.unpack) (pure . exitCodeOf) answer
                    }
            relay =
                Exception.try @IOException (Wire.receive connection) >>= \case
                    Right (Just (Terminal arrival)) -> atomically (writeTQueue incoming arrival) >> relay
                    Right (Just (HandedBack answer)) -> tryPutMVar handedOver answer >> relay
                    Right (Just (Greet _)) -> relay
                    _ -> atomically (writeTQueue incoming Hangup) >> void (tryPutMVar handedOver (Left Message.terminalGone))
        relaying <- forkIO relay
        outcome <- trySynchronous (session link) `finally` atomically (writeTVar closed True)
        killThread relaying
        void (Exception.try @IOException (say (Finished (either (Just . Text.pack . Exception.displayException) (const Nothing) outcome))))
    exitCodeOf code = if code == 0 then ExitSuccess else ExitFailure code
