-- | A program's client: the part of a window that has the terminal. It finds the program's server on its socket in the user's runtime directory, or starts it there, sends what the terminal sends and writes what the server says. It has no GHC and no app, so a program made only of this module and its few dependencies starts in a few milliseconds (`hekhal-client`).
module Hekhal.Internal.Client (
    socketPath,
    connect,
    attach,
    run,
    answerWithin,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (IOException, SomeAsyncException, bracketOnError, finally)
import Control.Exception qualified as Exception
import Control.Monad (forever, void, when)
import Data.ByteString.Builder (byteString)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Terminal.Link (Incoming (..), Link (..), withTTY)
import Hekhal.Internal.Wire (Greeting (..), ToClient (..), ToServer (..))
import Hekhal.Internal.Wire qualified as Wire
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket, SocketType (Stream))
import Network.Socket qualified as Socket
import System.Directory qualified as Directory
import System.Environment (lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (SeekMode (AbsoluteSeek), stderr)
import System.Posix.Files qualified as Files
import System.Posix.IO qualified as Posix
import System.Posix.Process qualified as Process
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)

-- | Where the server of this build listens, which is in the user's runtime directory: nowhere if there is none. It is named after the directory the server's executable is installed in, which in the Nix store is the build's own, so that each build has a server of its own.
socketPath :: FilePath -> IO (Maybe FilePath)
socketPath server =
    lookupEnv "XDG_RUNTIME_DIR" >>= traverse \runtime -> do
        let directory = runtime </> "hekhal"
        Directory.createDirectoryIfMissing True directory
        Files.setFileMode directory 0o700
        pure (directory </> takeFileName (takeDirectory (takeDirectory server)) <> ".sock")

-- | A connection to the server at the path, which is started first, from its executable, if nothing listens there. Clients that find no server start one under a file lock, so that two don't start one each. The server closes every descriptor but the passed socket, so that a client's connection held open in it doesn't outlive the server that has it.
connect :: FilePath -> FilePath -> IO Socket
connect path server =
    connected `Exception.catch` \(_ :: IOException) -> exclusively do
        connected `Exception.catch` \(_ :: IOException) -> startServer >> connected
  where
    connected = bracketOnError (Socket.socket AF_UNIX Stream Socket.defaultProtocol) Socket.close \socket -> socket <$ Socket.connect socket (SockAddrUnix path)
    exclusively action = do
        lock <- Posix.openFd (path <> ".lock") Posix.ReadWrite Posix.defaultFileFlags{Posix.creat = Just 0o600}
        (Posix.waitToSetLock lock (Posix.WriteLock, AbsoluteSeek, 0, 0) >> action) `finally` Posix.closeFd lock
    startServer = do
        Directory.removePathForcibly path
        listening <- Socket.socket AF_UNIX Stream Socket.defaultProtocol
        Socket.bind listening (SockAddrUnix path)
        Socket.listen listening 64
        handOn listening server

handOn :: Socket -> FilePath -> IO ()
handOn listening server = do
    state <- Directory.getXdgDirectory Directory.XdgState "hekhal"
    Directory.createDirectoryIfMissing True state
    _ <- Process.forkProcess do
        void Process.createSession
        Directory.setCurrentDirectory "/"
        Socket.withFdSocket listening \descriptor -> when (descriptor /= 3) (void (Posix.dupTo (Fd descriptor) (Fd 3)))
        Posix.setFdOption (Fd 3) Posix.CloseOnExec False
        nowhere <- Posix.openFd "/dev/null" Posix.ReadWrite Posix.defaultFileFlags
        written <- Posix.openFd (state </> "server.log") Posix.WriteOnly Posix.defaultFileFlags{Posix.creat = Just 0o600, Posix.append = True}
        mapM_ (uncurry (Posix.dupTo)) [(nowhere, Posix.stdInput), (written, Posix.stdOutput), (written, Posix.stdError)]
        open <- Directory.listDirectory "/proc/self/fd"
        mapM_ (\name -> when (read name > (3 :: Int)) (void (Exception.try @IOException (Posix.setFdOption (Fd (read name)) Posix.CloseOnExec True)))) open
        setEnv "LISTEN_FDS" "1"
        Process.executeFile server False ["--server"] Nothing
    Socket.close listening

-- | The seconds a client waits for its server's first message before giving up, so that a window nothing serves ends with a message instead of staying blank. Fewer than the ten within which a terminal's window may take a failure for a reason to open a shell instead (`hekhalWindow` in `config/`).
answerWithin :: Int
answerWithin = 8

-- | Gives the server the terminal until its session ends, and says what went wrong, if anything did, which includes the server going away and not answering at first (`answerWithin`).
attach :: Socket -> Link -> IO (Maybe Text)
attach socket link = do
    sending <- newMVar ()
    -- A server that is gone is noticed by receiving, which still gets what it said before it went.
    let say message = void (Exception.try @IOException (withMVar sending \() -> Wire.send socket message))
    say (Greet Greeting{directory = link.directory, environment = link.environment, trueColor = link.trueColor, size = link.size})
    forwarding <- forkIO (void (Exception.try @IOException (forever (link.receive >>= \case Returned -> pure (); arrival -> say (Terminal arrival)))))
    (timeout (answerWithin * 1_000_000) (Exception.try @IOException (Wire.receive socket)) >>= maybe (pure (Just (Message.serverSilent answerWithin))) (drawing say)) `finally` killThread forwarding
  where
    drawing say = \case
        Right (Just (Output bytes)) -> link.send (byteString bytes) >> next say
        Right (Just (Handover command)) -> do
            answer <- Exception.tryJust (\exception -> if isJust (Exception.fromException @SomeAsyncException exception) then Nothing else Just exception) (link.handOver command)
            say (HandedBack (either (Left . Text.pack . Exception.displayException) (Right . codeOf) answer))
            next say
        Right (Just (Finished reason)) -> pure reason
        _ -> pure (Just Message.serverStopped)
    next say = Exception.try @IOException (Wire.receive socket) >>= drawing say
    codeOf = \case
        ExitSuccess -> 0
        ExitFailure code -> code

-- | A window of the server whose executable is given, on this process's terminal: ends the process, with what went wrong on its standard error, if anything did.
run :: FilePath -> FilePath -> IO ()
run path server = connect path server >>= withTTY . attach >>= traverse_ (\failure -> Text.IO.hPutStrLn stderr failure >> exitFailure)
