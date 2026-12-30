{-# LANGUAGE Trustworthy #-}

-- | External commands. @[sh|grep -c #{word} *.hs|]@ is a script, with what it interpolates quoted for you. It runs where an action is wanted, and is a @Command@ elsewhere.
module Replumb.Command (
    Command,
    command,
    Shell (..),
    quote,
    capture,
    stream,
    attach,
    Output (..),
    CommandResult (..),
    CommandNotStarted (..),
    CommandFailed (..),
    Terminal (..),
    useTerminal,
    program,
) where

import Codec.Serialise qualified as Serialise
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.IO.Unlift qualified as MonadUnliftIO
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString qualified as ByteString
import Data.Char qualified as Char
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.String qualified as String
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time qualified as Time
import Data.Word qualified as Word
import GHC.Clock qualified as Clock
import GHC.Generics qualified as Generics
import GHC.IO.Handle (hDuplicate)
import Replumb.BuildTime (builtIn)
import Replumb.Display (Display (..), ToDisplay (..))
import Replumb.Internal.Directory qualified as Directory
import Replumb.Internal.Session (Terminal (..), program, useTerminal)
import Replumb.Internal.Session qualified as Session
import Replumb.Message qualified as Message
import Replumb.Text (ToText (..))
import System.Directory qualified as System.Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.FilePath qualified as FilePath
import System.IO qualified as IO
import System.Posix.IO qualified as Posix
import System.Posix.Signals qualified as Signals
import System.Posix.Types (Fd, ProcessGroupID, ProcessID)
import System.Process qualified as Process
import System.Timeout qualified as Timeout

-- | A program and its arguments, as they are passed on. Nothing runs until 'capture', 'stream' or 'attach'.
data Command = Command Text.Text [Text.Text]
    deriving (Generics.Generic)

instance Serialise.Serialise Command

-- | A command that runs the executable with the arguments.
command :: Text.Text -> [Text.Text] -> Command
command = Command

-- | What the script of an @sh@ quotation is: the 'Command' @sh -uc script@, which stops at a variable that isn't set, or the action that 'capture's it, so that binding a quotation in a @do@ runs it and @Job.start@ of one is given the command.
class Shell a where
    shell :: Text.Text -> a

instance Shell Command where
    shell script = Command "sh" ["-uc", script]

-- | The script, as 'shell' gives it: @capture [raw|…|]@.
instance String.IsString Command where
    fromString = shell . Text.pack

instance (MonadUnliftIO.MonadUnliftIO m, result ~ CommandResult) => Shell (m result) where
    shell = capture . shell

-- | The text as one word of a shell script, in single quotes.
quote :: Text.Text -> Text.Text
quote text = "'" <> Text.replace "'" "'\\''" text <> "'"

-- | What a command said, how it ended and how long it took: by a signal, its exit code is the signal's number, negated.
data CommandResult = CommandResult {exitCode :: Exit.ExitCode, duration :: Time.NominalDiffTime, stdout :: Text.Text, stderr :: Text.Text}
    deriving (Eq, Show)

instance Serialise.Serialise CommandResult where
    encode CommandResult{exitCode, duration, stdout, stderr} = Serialise.encode (exitCode, toRational duration, stdout, stderr)
    decode = (\(exitCode, duration, stdout, stderr) -> CommandResult{exitCode, duration = fromRational duration, stdout, stderr}) <$> Serialise.decode

instance ToText CommandResult where
    toText CommandResult{exitCode, stdout, stderr} = Text.intercalate "\n" (["exit code " <> Text.pack (show (exitNumber exitCode))] <> section "stdout" stdout <> section "stderr" stderr)
      where
        section name text = [name <> ":\n" <> overwritten text | not (Text.null text)]

exitNumber :: Exit.ExitCode -> Int
exitNumber = \case
    Exit.ExitSuccess -> 0
    Exit.ExitFailure failed -> failed

-- | What it wrote to stdout, then what it wrote to stderr under @stderr:@ if it wrote any, then the exit code if it isn't zero. The output is shown as a terminal shows it: a line's text that a carriage return overwrites is left out, so the many steps of a progress meter (git's @Counting objects@) are only its last.
instance ToDisplay CommandResult where
    toDisplay CommandResult{exitCode, stdout, stderr} = pure (Stack (Plain <$> filter (not . Text.null) [overwritten stdout, if Text.null stderr then "" else "stderr:\n" <> overwritten stderr, if exitCode == Exit.ExitSuccess then "" else "exit code " <> Text.pack (show (exitNumber exitCode))]))

overwritten :: Text.Text -> Text.Text
overwritten = Text.intercalate "\n" . fmap (last . Text.splitOn "\r" . Text.dropWhileEnd (== '\r')) . Text.splitOn "\n"

-- | A command run on the host's terminal ended with a failure: its exit code.
newtype CommandFailed = CommandFailed Exit.ExitCode
    deriving (Eq, Show)

instance Exception.Exception CommandFailed where
    displayException (CommandFailed code) = Text.unpack (Message.commandFailed (exitNumber code))

-- | The command never started, and this is why: the executable isn't there, or can't run.
newtype CommandNotStarted = CommandNotStarted Text.Text
    deriving (Eq, Show)

instance Exception.Exception CommandNotStarted where
    displayException (CommandNotStarted why) = Text.unpack (Message.commandDidNotStart why)

outputLimit :: Int
outputLimit = 1024 * 1024

memoryLimit :: Word.Word64
memoryLimit = 4 * 1024 * 1024 * 1024

-- | What a command wrote, as it wrote it.
data Output = Stdout ByteString.ByteString | Stderr ByteString.ByteString
    deriving (Eq, Ord, Show, Generics.Generic)

instance Serialise.Serialise Output

-- | Runs the command to its end, and gives its exit code, stdout and stderr. Cancelling the action stops the program: @SIGTERM@ to its process group, and @SIGKILL@ ten seconds later if it hasn't ended. Its stdin is empty. It runs in the statement's directory with at most 4 GiB of memory, and a mebibyte of each stream is kept: write longer output to a file.
capture :: (MonadUnliftIO.MonadUnliftIO m) => Command -> m CommandResult
capture toRun = do
    kept <- MonadIO.liftIO (IORef.newIORef (Kept 0 mempty, Kept 0 mempty))
    started <- MonadIO.liftIO Clock.getMonotonicTime
    exitCode <- stream toRun \case
        Stdout bytes -> MonadIO.liftIO (IORef.modifyIORef' kept (\(out, err) -> (keep bytes out, err)))
        Stderr bytes -> MonadIO.liftIO (IORef.modifyIORef' kept (\(out, err) -> (out, keep bytes err)))
    (stdout, stderr) <- MonadIO.liftIO (IORef.readIORef kept)
    finished <- MonadIO.liftIO Clock.getMonotonicTime
    pure CommandResult{exitCode, duration = realToFrac (finished - started), stdout = decode stdout, stderr = decode stderr}

-- | Runs the command to its end, calling back with what it writes as it writes it (one call at a time), and gives its exit code. Cancelling the action stops the program as 'capture' does. Its stdin is empty.
stream :: (MonadUnliftIO.MonadUnliftIO m) => Command -> (Output -> m ()) -> m Exit.ExitCode
stream toRun onOutput =
    MonadUnliftIO.withRunInIO \run -> do
        calling <- MVar.newMVar ()
        context <- Session.current
        let pump output from = do
                IO.hSetBinaryMode from True
                let loop = do
                        chunk <- ByteString.hGetSome from 65536
                        Monad.unless (ByteString.null chunk) (MVar.withMVar calling (\() -> run (onOutput (output chunk))) >> loop)
                loop
        Exception.bracket (run (start Captured toRun)) (\running -> stopProcess running.process >> Monad.forM_ [running.stdin, running.stdout, running.stderr] (mapM_ IO.hClose)) \running -> case (running.stdin, running.stdout, running.stderr) of
            (Just input, Just output, Just errors) -> do
                IO.hClose input
                Async.concurrently_ (Session.inheriting context (pump Stdout output)) (Session.inheriting context (pump Stderr errors))
                Process.waitForProcess running.process
            _ -> Exception.throwIO (CommandNotStarted Message.outputNotPiped)

-- | Runs the command to its end on the terminal the host gave ('useTerminal'): it reads from it and writes its output and errors to it, so a program that wants a terminal has one, as the leader of a session of its own with the terminal its controlling one. It has the environment other commands have, and the host's variables over it, and no memory limit, as what runs on a terminal is run by a person. Gives nothing if the program exits with 0 and throws 'CommandFailed' otherwise; cancelling the action stops the program as 'capture' does. Without a terminal it throws 'CommandNotStarted'.
attach :: (MonadIO.MonadIO m) => Command -> m ()
attach toRun = MonadIO.liftIO do
    Session.currentTerminal >>= \case
        Nothing -> Exception.throwIO (CommandNotStarted Message.noTerminal)
        Just terminal -> do
            code <- terminal.within \descriptor -> Exception.bracket (start (OnTerminal terminal.variables descriptor) toRun) (stopProcess . (.process)) (Process.waitForProcess . (.process))
            Monad.when (code /= Exit.ExitSuccess) (Exception.throwIO (CommandFailed code))

data Wiring = Captured | OnTerminal [(String, String)] Fd

data Running = Running {stdin :: Maybe IO.Handle, stdout :: Maybe IO.Handle, stderr :: Maybe IO.Handle, process :: Process.ProcessHandle}

start :: (MonadIO.MonadIO m) => Wiring -> Command -> m Running
start wiring (Command executable arguments) = do
    environment <- Map.fromList . fmap (\(name, value) -> (Text.pack name, Text.pack value)) . Map.toList <$> MonadIO.liftIO Session.variables
    Session.Layer{directories = extra, environment = addedVariables} <- MonadIO.liftIO Session.currentLayer
    directory <- MonadIO.liftIO Session.workingDirectory
    let added = Map.mapKeys Text.pack (Text.pack <$> addedVariables)
    hidden <- MonadIO.liftIO (maybe [] (fmap Text.pack . FilePath.splitSearchPath) <$> Environment.lookupEnv "REPLUMB_COMMAND_WITHOUT")
    let searched = extra <> FilePath.splitSearchPath (maybe "" Text.unpack (Map.lookup "PATH" environment))
        kept = Map.withoutKeys environment (Set.fromList hidden)
        withPath = Map.insert "PATH" (Text.pack (List.intercalate ":" searched)) . (added <>)
        (passed, starter, starterArguments) = case wiring of
            Captured -> (withPath kept, $(builtIn "prlimit"), ["--data=" <> show memoryLimit, "--"])
            OnTerminal variables _ -> (Map.fromList (Bifunctor.bimap Text.pack Text.pack <$> variables) <> withPath kept, $(builtIn "setsid"), ["--ctty", "--"])
        onTerminal descriptor = Posix.dup descriptor >>= closingOnExec
        stream' = case wiring of
            Captured -> pure Process.CreatePipe
            OnTerminal _ descriptor -> Process.UseHandle <$> onTerminal descriptor
    MonadIO.liftIO $ Exception.mask_ do
        found <-
            if '/' `elem` Text.unpack executable
                then Directory.doesFileExist (Text.unpack executable) >>= \exists -> if exists then System.Directory.executable <$> Directory.getPermissions (Text.unpack executable) else pure False
                else Maybe.listToMaybe <$> Directory.findExecutablesInDirectories searched (Text.unpack executable) <&> Maybe.isJust
        Monad.unless found (Exception.throwIO (CommandNotStarted (Message.noExecutable executable)))
        (errorRead, errorWrite) <- case wiring of
            Captured -> Bifunctor.first Just <$> createPipe
            OnTerminal _ descriptor -> (Nothing,) <$> onTerminal descriptor
        outcome <- Exception.try @Exception.IOException do
            input <- stream'
            output <- stream'
            errorOutput <- duplicate errorWrite
            Process.createProcess
                (Process.proc starter (starterArguments <> (Text.unpack executable : (Text.unpack <$> arguments))))
                    { Process.cwd = Just directory
                    , Process.env = Just [(Text.unpack name, Text.unpack value) | (name, value) <- Map.toList passed]
                    , Process.std_in = input
                    , Process.std_out = output
                    , Process.std_err = Process.UseHandle errorOutput
                    , Process.new_session = case wiring of Captured -> True; OnTerminal _ _ -> False
                    , -- A pipe's write end that another process inherits keeps the reader waiting for its end.
                      Process.close_fds = True
                    }
        IO.hClose errorWrite
        case outcome of
            Left failure -> Exception.throwIO (CommandNotStarted (Text.pack (Exception.displayException failure)))
            Right (stdin, stdout, _, process) -> pure Running{stdin, stdout, stderr = errorRead, process}

createPipe :: IO (IO.Handle, IO.Handle)
createPipe = do
    (readEnd, writeEnd) <- Posix.createPipe
    (,) <$> closingOnExec readEnd <*> closingOnExec writeEnd

duplicate :: IO.Handle -> IO IO.Handle
duplicate handle = hDuplicate handle >>= Posix.handleToFd >>= closingOnExec

closingOnExec :: Fd -> IO IO.Handle
closingOnExec descriptor = Posix.setFdOption descriptor Posix.CloseOnExec True >> Posix.fdToHandle descriptor

data Kept = Kept Int [ByteString.ByteString]

keep :: ByteString.ByteString -> Kept -> Kept
keep bytes (Kept size chunks) = Kept (size + ByteString.length bytes) (ByteString.take (max 0 (outputLimit - size)) bytes : chunks)

decode :: Kept -> Text.Text
decode (Kept size chunks) = Text.Encoding.decodeUtf8Lenient (ByteString.concat (reverse chunks)) <> if size > outputLimit then "\n[output past 1 MiB dropped]" else ""

stopProcess :: Process.ProcessHandle -> IO ()
stopProcess handle =
    Process.getProcessExitCode handle >>= \case
        Just _ -> pure ()
        Nothing ->
            Process.getPid handle >>= mapM_ \pid -> do
                signalSession Signals.sigTERM pid
                Timeout.timeout 10000000 (Process.waitForProcess handle) >>= \case
                    Just _ -> pure ()
                    Nothing -> signalSession Signals.sigKILL pid >> Monad.void (Process.waitForProcess handle)
  where
    signalSession signal pid = sessionGroups pid >>= mapM_ (Exception.try @Exception.IOException . Signals.signalProcessGroup signal)

-- The process groups of the session that the process leads: @timeout@ and an interactive shell's jobs are in groups of their own.
sessionGroups :: ProcessID -> IO [ProcessGroupID]
sessionGroups leader = do
    processes <- filter (all Char.isDigit) <$> System.Directory.listDirectory "/proc"
    statistics <- traverse (\process -> Exception.try @Exception.IOException (ByteString.readFile ("/proc" FilePath.</> process FilePath.</> "stat"))) processes
    pure (List.nub (leader : [read (Text.unpack group) | Right line <- statistics, _state : _parent : group : session : _ <- [afterName line], session == Text.pack (show leader)]))
  where
    -- The program's name, in parentheses, may have spaces and parentheses itself.
    afterName = Text.words . Text.takeWhileEnd (/= ')') . Text.Encoding.decodeUtf8Lenient
