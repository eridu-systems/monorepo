-- | A terminal somewhere: what an app's session reads from and writes to, whether the terminal is this process's own or another's across a socket. The terminal's modes belong to the process that has it: 'withTTY' puts them as they were when it ends, so a session that is somewhere else can't leave the terminal in raw mode by ending badly.
module Hekhal.Internal.Terminal.Link (
    Link (..),
    Incoming (..),
    Command (..),
    withTTY,
) where

import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.MVar (MVar, newMVar)
import Control.Concurrent.STM (STM, TQueue, atomically, newTQueueIO, readTQueue, retry, writeTQueue)
import Control.Exception (SomeException, bracket, catch, displayException, finally)
import Control.Monad (void)
import Data.Binary (Binary)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (Builder, hPutBuilder)
import Data.Foldable (traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Generics (Generic)
import GHC.IO.Handle.FD (fdToHandle')
import System.Console.Terminal.Size qualified as Size
import System.Directory qualified as Directory
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (BufferMode (..), Handle, IOMode (WriteMode), hFlush, hPutStrLn, hSetBinaryMode, hSetBuffering, stderr, stdin)
import System.Posix.Env qualified as Posix
import System.Posix.IO (dup, dupTo, stdError, stdInput, stdOutput)
import System.Posix.Process (ProcessStatus (..), createProcessGroupFor, executeFile, exitImmediately, forkProcess, getProcessGroupID, getProcessID, getProcessStatus)
import System.Posix.Signals (Handler (..), emptySignalSet, installHandler, setSignalMask, sigCONT, sigPIPE, sigTTOU, signalProcessGroup)
import System.Posix.Signals.Exts (windowChange)
import System.Posix.Terminal (
    TerminalAttributes,
    TerminalMode (..),
    TerminalState (Immediately),
    getTerminalAttributes,
    setTerminalAttributes,
    setTerminalProcessGroupID,
    withMinInput,
    withTime,
    withoutMode,
 )
import System.Posix.Types (Fd)

-- | What reaches a session from its terminal: what the terminal sent, a new size, the end of it, or that a program it handed the terminal to has given it back, which leaves the screen to be drawn again from nothing.
data Incoming = Bytes ByteString | Resized Int Int | Hangup | Returned
    deriving stock (Generic)

instance Binary Incoming

-- | A program to run with the terminal to itself, as a shell runs one: found on the path of the environment, in the directory.
data Command = Command {program :: FilePath, arguments :: [String], directory :: FilePath, environment :: [(String, String)]}
    deriving stock (Generic)

instance Binary Command

-- | A terminal: its size when the session starts, whether it does true colour, the directory and the environment its user is in, the next thing it sends, a way to write to it, a way to give it to a program until that ends (with its exit code, as a shell tells it: 128 and the signal if a signal ended it), after which `Returned` is the next thing it sends, whether it is passed through to a program on a terminal of the app's (`Hekhal.Internal.Terminal.Foreground`): the app draws only when it isn't, and `closing`, which waits until the window is gone, when what runs in it is stopped. A window keeps its link in its REPL's session (`Replumb.Scope.keep`), where its statements find it.
data Link = Link
    { size :: (Int, Int)
    , trueColor :: Bool
    , directory :: FilePath
    , environment :: [(String, String)]
    , receive :: IO Incoming
    , send :: Builder -> IO ()
    , handOver :: Command -> IO ExitCode
    , passing :: MVar Bool
    , closing :: STM ()
    }

-- | The terminal this process runs in, in raw mode on the alternate screen with the mouse reported, and as it was when the action ends. It is drawn on a copy of the process's standard output (not made non-blocking, as the terminal's other descriptors share it and standard input is read blocking), so that the process can have its own streams taken over (`Replumb.REPL.captureProcessOutput`) without its output landing on the screen.
withTTY :: (Link -> IO a) -> IO a
withTTY action = do
    original <- getTerminalAttributes stdInput
    incoming <- newTQueueIO
    reading <- newIORef Nothing
    terminalFd <- dup stdOutput
    tty <- dup terminalFd >>= \descriptor -> fdToHandle' (fromIntegral descriptor) Nothing False "terminal" WriteMode True
    bracket (enter tty original) (\_ -> readIORef reading >>= traverse_ killThread >> leave tty original) \_ -> do
        void (installHandler windowChange (Catch (terminalSize tty >>= \(width, height) -> atomically (writeTQueue incoming (Resized width height)))) Nothing)
        startReading reading incoming
        size <- terminalSize tty
        trueColor <- maybe False (`elem` ["truecolor", "24bit"]) <$> lookupEnv "COLORTERM"
        directory <- Directory.getCurrentDirectory
        environment <- getEnvironment
        passing <- newMVar False
        action Link{size, trueColor, directory, environment, passing, closing = retry, receive = atomically (readTQueue incoming), send = \output -> hPutBuilder tty output >> hFlush tty, handOver = foreground tty terminalFd original incoming reading}

enter :: Handle -> TerminalAttributes -> IO ()
enter tty original = do
    let raw = foldl withoutMode original [ProcessInput, EnableEcho, KeyboardInterrupts, StartStopOutput, MapCRtoLF, InterruptOnBreak, ExtendedFunctions, StripHighBit]
    setTerminalAttributes stdInput (raw `withMinInput` 1 `withTime` 0) Immediately
    hSetBinaryMode stdin True
    hSetBuffering stdin NoBuffering
    hSetBuffering tty (BlockBuffering Nothing)
    ByteString.hPut tty "\ESC[?1049h\ESC[?1000h\ESC[?1006h\ESC[?25l" >> hFlush tty

leave :: Handle -> TerminalAttributes -> IO ()
leave tty original = do
    ByteString.hPut tty "\ESC[<u\ESC[?1006l\ESC[?1000l\ESC[0 q\ESC[?25h\ESC[?1049l" >> hFlush tty
    setTerminalAttributes stdInput original Immediately

startReading :: IORef (Maybe ThreadId) -> TQueue Incoming -> IO ()
startReading reading incoming = forkIO (readStandardInput incoming) >>= writeIORef reading . Just

readStandardInput :: TQueue Incoming -> IO ()
readStandardInput incoming = do
    chunk <- ByteString.hGetSome stdin 4096
    if ByteString.null chunk
        then atomically (writeTQueue incoming Hangup)
        else atomically (writeTQueue incoming (Bytes chunk)) >> readStandardInput incoming

foreground :: Handle -> Fd -> TerminalAttributes -> TQueue Incoming -> IORef (Maybe ThreadId) -> Command -> IO ExitCode
foreground tty terminalFd original incoming reading command = do
    readIORef reading >>= traverse_ killThread
    previous <- installHandler sigTTOU Ignore Nothing
    (leave tty original >> forkProcess (execute terminalFd command) >>= waiting) `finally` do
        setTerminalProcessGroupID stdInput =<< getProcessGroupID
        void (installHandler sigTTOU previous Nothing)
        enter tty original
        startReading reading incoming
        (width, height) <- terminalSize tty
        atomically (writeTQueue incoming (Resized width height) >> writeTQueue incoming Returned)
  where
    waiting pid =
        getProcessStatus True True pid >>= \case
            Just (Exited code) -> pure code
            Just (Terminated signal _) -> pure (ExitFailure (128 + fromIntegral signal))
            Just (Stopped _) -> signalProcessGroup sigCONT pid >> waiting pid
            Nothing -> waiting pid

execute :: Fd -> Command -> IO ()
execute terminalFd command =
    ( do
        mapM_ (dupTo terminalFd) [stdOutput, stdError]
        pid <- getProcessID
        void (createProcessGroupFor pid)
        setTerminalProcessGroupID stdInput pid
        void (installHandler sigTTOU Default Nothing)
        void (installHandler sigPIPE Default Nothing)
        setSignalMask emptySignalSet
        Posix.setEnvironment command.environment
        Directory.setCurrentDirectory command.directory
        executeFile command.program True command.arguments Nothing
    )
        `catch` \(failure :: SomeException) -> hPutStrLn stderr (command.program <> ": " <> displayException failure) >> exitImmediately (ExitFailure 127)

terminalSize :: Handle -> IO (Int, Int)
terminalSize tty = maybe (80, 24) (\window -> (Size.width window, Size.height window)) <$> Size.hSize tty
