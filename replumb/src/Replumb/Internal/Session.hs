-- | What a REPL's statements have of the host's session, apart from the process. It is the directory they run in, the environment and the layer of directories and variables that commands get, the scopes entered, the terminal commands run on, what ends the session, and what the host keeps in it. A 'Session' is the REPL's (a REPL has many, one for each window of a host), and each statement runs in a 'Context' made from it when the statement is compiled: its own copy of the directory and layer, which what it changes (@cd@, entering a scope) also changes in the session, so that statements compiled later start from it and statements running meanwhile don't move. A thread has the context of the statement it runs in, set by 'withContext'; replumb's 'Replumb.Async.async' passes it on, a thread forked otherwise has none, and then the directory is the process's and the session is 'defaultSession'. The map from threads to their contexts is global to the process (as are 'defaultSession' and the layers entered by thread), because a statement is plain @IO@ with no argument to carry its environment in. The process's environment is never changed by a session: commands get the session's own, so sessions of one process don't see each other's, and neither do concurrent actions. A scoped layer ('withScopedLayer') is a thread's own, for the length of an action.
module Replumb.Internal.Session (
    Layer (..),
    Terminal (..),
    Frame (..),
    Stream (..),
    Sink (..),
    Session (..),
    Context (..),
    newSession,
    defaultSession,
    snapshot,
    withContext,
    inheriting,
    current,
    emit,
    emitValue,
    valueText,
    coloured,
    currentSession,
    variables,
    findProgram,
    program,
    keep,
    kept,
    workingDirectory,
    resolve,
    changeDirectory,
    sessionLayer,
    replaceSessionLayer,
    withScopedLayer,
    currentLayer,
    useTerminal,
    currentTerminal,
) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Dynamic qualified as Dynamic
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Typeable qualified as Typeable
import GHC.Exts qualified as Exts
import Replumb.Message qualified as Message
import Replumb.Wire (Display, plain)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.IO qualified as IO
import System.IO.Unsafe qualified as Unsafe
import System.Posix.Types (Fd)

-- | Directories to put before the @PATH@ and variables to set for commands.
data Layer = Layer {directories :: [FilePath], environment :: Map.Map String String}

-- | The first layer's directories come first, and its variables win.
instance Semigroup Layer where
    Layer firstDirectories firstEnvironment <> Layer laterDirectories laterEnvironment =
        Layer (firstDirectories <> laterDirectories) (firstEnvironment <> laterEnvironment)

instance Monoid Layer where
    mempty = Layer [] Map.empty

-- | A terminal that a host gives its commands: the variables a program on it is told of (@TERM@, say), and a way to run an action with it, which is given the descriptor of the terminal's end that the program's standard streams are, and gives the program's exit code. The host sets the terminal up before the action, shows what the program writes on it, and puts it away after.
data Terminal = Terminal {variables :: [(String, String)], within :: (Fd -> IO Exit.ExitCode) -> IO Exit.ExitCode}

-- | What a scope saves: the session's layer and directory.
data Frame = Frame {layer :: Layer, workingDirectory :: FilePath}

-- | Which stream something was written to: a program's standard output or error, or, for a host that has only text ('Replumb.REPL.textSink'), the shown value of an expression that a later statement follows, as its plain text and a newline, which it may set apart from the output.
data Stream = Standard | Error | Value
    deriving (Eq, Show)

-- | Where a statement's output goes, as it is written, and the value of each expression that a later statement follows, in order with it, and whether what shows it draws the colours that programs write as SGR escape sequences, for output that a program colours only when it is asked to ('coloured'). The host numbers its statements' sinks by `identity`, so that what it is told of a statement, by a thread that has its context ('Replumb.Scope.statementOutput', as a terminal's `within` has), is told with its number.
data Sink = Sink {write :: Stream -> ByteString -> IO (), value :: Display -> IO (), colours :: Bool, identity :: Int}

-- | What the statements of one window of a host share. A directory of nothing is the process's, and so is an environment of nothing. Output of a thread that has this session's context but no sink goes to the stray sink, if there is one.
data Session = Session
    { directory :: IORef.IORef (Maybe FilePath)
    , environment :: Maybe (Map.Map String String)
    , layer :: IORef.IORef Layer
    , frames :: IORef.IORef [Frame]
    , terminal :: IORef.IORef (Maybe Terminal)
    , ended :: IORef.IORef (IO ())
    , stray :: IORef.IORef (Maybe Sink)
    , values :: IORef.IORef (Map.Map Typeable.TypeRep Dynamic.Dynamic)
    }

-- | What a statement has: its session, its own directory and layer, how it runs in the host's monad, what it asks of the REPL, and where its output goes (the process's streams if nowhere), the last three as the REPL gives them.
data Context = Context
    { session :: Session
    , directory :: IORef.IORef (Maybe FilePath)
    , layer :: IORef.IORef Layer
    , runner :: Maybe (Exts.Any -> IO Exts.Any)
    , introduction :: Maybe Exts.Any
    , output :: Maybe Sink
    }

-- | A session in the directory and with the environment, which are the process's if nothing.
newSession :: Maybe FilePath -> Maybe (Map.Map String String) -> IO Session
newSession directory environment = do
    directoryRef <- IORef.newIORef directory
    layer <- IORef.newIORef mempty
    frames <- IORef.newIORef []
    terminal <- IORef.newIORef Nothing
    ended <- IORef.newIORef (Exception.throwIO (userError (Text.unpack Message.noScopeToExit)))
    stray <- IORef.newIORef Nothing
    values <- IORef.newIORef Map.empty
    pure Session{directory = directoryRef, environment, layer, frames, terminal, ended, stray, values}

-- | The session of a thread that has no context: in the process's directory, with no terminal.
defaultSession :: Session
defaultSession = Unsafe.unsafePerformIO (newSession Nothing Nothing)
{-# NOINLINE defaultSession #-}

-- | A context for a statement of the session, with the session's directory and layer as they are, the runner that runs its host's actions, what it asks of the REPL and where its output goes.
snapshot :: Session -> Maybe (Exts.Any -> IO Exts.Any) -> Maybe Exts.Any -> Maybe Sink -> IO Context
snapshot session runner introduction output = do
    directory <- IORef.readIORef session.directory >>= IORef.newIORef
    layer <- IORef.readIORef session.layer >>= IORef.newIORef
    pure Context{session, directory, layer, runner, introduction, output}

data Registry = Registry {scoped :: Map.Map Concurrent.ThreadId [Layer], contexts :: Map.Map Concurrent.ThreadId Context}

registry :: IORef.IORef Registry
registry = Unsafe.unsafePerformIO (IORef.newIORef Registry{scoped = Map.empty, contexts = Map.empty})
{-# NOINLINE registry #-}

-- | Runs the action with the context as the calling thread's, which is what it was before after.
withContext :: Context -> IO a -> IO a
withContext context action = do
    thread <- Concurrent.myThreadId
    let set update = IORef.atomicModifyIORef' registry \now -> (now{contexts = update now.contexts}, ())
    before <- Map.lookup thread . (.contexts) <$> IORef.readIORef registry
    Exception.bracket_ (set (Map.insert thread context)) (set (Map.alter (const before) thread)) action

-- | Runs the action with the context, if there is one, as 'withContext' does: for a thread that the calling thread starts.
inheriting :: Maybe Context -> IO a -> IO a
inheriting context action = maybe action (`withContext` action) context

-- | The calling thread's context, if it has one.
current :: IO (Maybe Context)
current = do
    thread <- Concurrent.myThreadId
    Map.lookup thread . (.contexts) <$> IORef.readIORef registry

-- | The calling thread's session.
currentSession :: IO Session
currentSession = maybe defaultSession (.session) <$> current

currentDirectory :: IO (Maybe FilePath)
currentDirectory = current >>= maybe (pure Nothing) (IORef.readIORef . (.directory))

-- | The directory the calling thread's statement runs in.
workingDirectory :: IO FilePath
workingDirectory = currentDirectory >>= maybe Directory.getCurrentDirectory pure

-- | The path as it is if it is absolute, and under the working directory otherwise; the process's relative paths are as they are, where a statement has no directory of its own.
resolve :: FilePath -> IO FilePath
resolve path = maybe path (</> path) <$> currentDirectory

-- | Makes the directory the calling thread's statement's, and its session's. Without a context it is the process's.
changeDirectory :: FilePath -> IO ()
changeDirectory path =
    current >>= \case
        Nothing -> Directory.setCurrentDirectory path
        Just context -> do
            absolute <- resolve path >>= Directory.canonicalizePath
            IORef.writeIORef context.directory (Just absolute)
            IORef.writeIORef context.session.directory (Just absolute)

-- | The layer the calling thread's statement has of its session.
sessionLayer :: IO Layer
sessionLayer = current >>= maybe (IORef.readIORef defaultSession.layer) (IORef.readIORef . (.layer))

-- | Makes the layer the statement's and the session's.
replaceSessionLayer :: Layer -> IO ()
replaceSessionLayer layer =
    current >>= \case
        Nothing -> IORef.writeIORef defaultSession.layer layer
        Just context -> IORef.writeIORef context.layer layer >> IORef.writeIORef context.session.layer layer

-- | Runs the action with the layer first on its thread's; scopes nest, the inner one first.
withScopedLayer :: Layer -> IO a -> IO a
withScopedLayer layer action = do
    thread <- Concurrent.myThreadId
    let set update = IORef.atomicModifyIORef' registry \now -> (now{scoped = update now.scoped}, ())
        enter = set (Map.insertWith (<>) thread [layer])
        leave = set (Map.update (\layers -> if length layers == 1 then Nothing else Just (drop 1 layers)) thread)
    Exception.bracket_ enter leave action

-- | The calling thread's layers, innermost first, then its statement's, as one.
currentLayer :: IO Layer
currentLayer = do
    thread <- Concurrent.myThreadId
    now <- IORef.readIORef registry
    base <- sessionLayer
    pure (mconcat (Map.findWithDefault [] thread now.scoped <> [base]))

-- | The environment that commands start from, before the layers: the calling thread's session's, or the process's.
variables :: IO (Map.Map String String)
variables = currentSession >>= maybe (Map.fromList <$> Environment.getEnvironment) pure . (.environment)

-- | The executable of this name: in the directories of the calling thread's layers, then on the session's @PATH@, then on the process's, so that a server whose own @PATH@ is minimal still finds what its windows' do.
findProgram :: String -> IO (Maybe FilePath)
findProgram name = do
    extra <- (.directories) <$> currentLayer
    sessionPath <- Map.lookup "PATH" <$> variables
    processPath <- FilePath.getSearchPath
    Maybe.listToMaybe <$> Directory.findExecutablesInDirectories (extra <> FilePath.splitSearchPath (Maybe.fromMaybe "" sessionPath) <> processPath) name

-- | What to start for a program of this name: the executable 'findProgram' finds, else the name, which the system then looks up itself (and so fails with its own message).
program :: String -> IO FilePath
program name = Maybe.fromMaybe name <$> findProgram name

-- | Keeps the value in the calling thread's session, where a statement of it finds it with 'kept': one value of each type, which a host uses for what a window has and its statements need.
keep :: forall a. (Typeable.Typeable a) => a -> IO ()
keep value = currentSession >>= \session -> IORef.modifyIORef' session.values (Map.insert (Typeable.typeRep (Typeable.Proxy @a)) (Dynamic.toDyn value))

-- | The value of the type that the calling thread's session keeps, if it does.
kept :: forall a. (Typeable.Typeable a) => IO (Maybe a)
kept = currentSession >>= \session -> (Dynamic.fromDynamic =<<) . Map.lookup (Typeable.typeRep (Typeable.Proxy @a)) <$> IORef.readIORef session.values

-- | Makes the terminal the one commands that want a terminal run on, in the calling thread's session.
useTerminal :: Terminal -> IO ()
useTerminal terminal = currentSession >>= \session -> IORef.writeIORef session.terminal (Just terminal)

-- | The terminal the host gave, if it did.
currentTerminal :: IO (Maybe Terminal)
currentTerminal = currentSession >>= IORef.readIORef . (.terminal)

-- | Writes to the calling thread's statement's output, which is the process's standard output or error where it has none: what a thread that has a session but no sink writes there goes to the session's stray sink ("Replumb.Internal.ProcessOutput").
emit :: Stream -> ByteString -> IO ()
emit stream bytes =
    current >>= \case
        Just Context{output = Just sink} -> sink.write stream bytes
        _ -> toProcess stream bytes

-- | Shows the value in the calling thread's statement's output, as 'emit' writes to it.
emitValue :: Display -> IO ()
emitValue display =
    current >>= \case
        Just Context{output = Just sink} -> sink.value display
        _ -> toProcess Value (Text.Encoding.encodeUtf8 (valueText display))

-- | A value as it is written where there is only text.
valueText :: Display -> Text.Text
valueText display = plain display <> "\n"

-- | Whether the calling thread's statement has output that draws colours, which replumb's commands that stream a program's output ask the program for ('Replumb.Git.status' asks for git's).
coloured :: IO Bool
coloured =
    current >>= \case
        Just Context{output = Just sink} -> pure sink.colours
        _ -> pure False

toProcess :: Stream -> ByteString -> IO ()
toProcess stream bytes = ByteString.hPut handle bytes >> IO.hFlush handle
  where
    handle = case stream of Standard -> IO.stdout; Error -> IO.stderr; Value -> IO.stdout
