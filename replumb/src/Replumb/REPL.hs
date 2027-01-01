-- | A REPL: GHC, as an interpreter that loads a generation of an RC module and runs statements, in IO or in the monad of its host. One thread owns it for as long as the host lives, and everything else asks it through a channel, as values it made need it to stay alive.
--
-- The repl's thread holds the session only for what a request needs: a statement is compiled in one request, runs in a thread GHC starts for it in the thread that asked, with no request waiting on it, and has what it bound added to the scope in another. Statements therefore run at once, and queries (completions, @typeOf@, a statement's own) are answered while they do. What belongs to the process, not to a statement, is shared by those that run at once: the working directory, the environment, and the session's layer of commands' paths ('Replumb.Scope' frames).
module Replumb.REPL (
    Configuration (..),
    REPL (completionCache),
    inSession,
    newSession,
    newScope,
    copyScope,
    blankScope,
    withOutput,
    strayOutput,
    textSink,
    withProcessOutput,
    Session.Stream (..),
    Session.Sink (..),
    Introspection (..),
    Asking (..),
    Bridge.Runner (..),
    ioConfiguration,
    newREPL,
    ghcFlags,
    loadGeneration,
    preparing,
    evaluate,
    execStatement,
    bind,
    rebind,
    introspection,
    unscope,
    enable,
    disable,
    load,
    reload,
    loadedFiles,
    onSession,
    saveSearchIndex,
) where

import Control.Applicative ((<|>))
import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.Chan qualified as Chan
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Either qualified as Either
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.Encoding.Error qualified as Text.Encoding
import Data.Typeable (Typeable)
import Data.Unique qualified as Unique
import Data.Void qualified as Void
import GHC qualified
import GHC.Builtin.Names qualified as GHC (pRELUDE_NAME)
import GHC.Data.FastString qualified as GHC (mkFastString)
import GHC.Data.StringBuffer qualified as GHC (hGetStringBuffer)
import GHC.Driver.Config.Parser qualified as GHC (initParserOpts)
import GHC.Driver.DynFlags qualified as GHC (ModRenaming (..), PackageArg (..), PackageDBFlag (..), PackageFlag (..), PkgDbRef (..), gopt_set)
import GHC.Driver.Env qualified as GHC (hscInterp, hscSetFlags, hscUpdateHUG, runInteractiveHsc)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Main qualified as GHC (hscParseType)
import GHC.Driver.Monad qualified as GHC (Ghc (..), Session (..), modifySession, reflectGhc, reifyGhc)
import GHC.Iface.Env qualified as GHC (lookupNameCache)
import GHC.LanguageExtensions.Type (Extension)
import GHC.Linker.Loader qualified as GHC (Loader (..), LoaderState, getLoaderState)
import GHC.Parser qualified as GHC (parseHeader)
import GHC.Parser.Lexer qualified as GHC (ParseResult (..), initParserState, unP)
import GHC.Paths qualified
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..), emptyInteractiveContext)
import GHC.Runtime.Interpreter.Types qualified as GHC (Interp (..))
import GHC.Types.Name.Occurrence qualified as GHC (mkTcOcc)
import GHC.Types.SrcLoc qualified as GHC (mkRealSrcLoc)
import GHC.Unit.Env qualified as GHC (HomeUnitEnv (..), UnitEnv (..), ue_renameUnitId, ue_updateHomeUnitEnv, unitEnv_map)
import GHC.Unit.Home qualified as GHC (GenHomeUnit (..))
import GHC.Unit.Types qualified as GHC (stringToUnitId)
import GHC.Utils.Outputable qualified as GHC (ppr)
import Language.Haskell.TH.Syntax qualified as TH
import Replumb.Code (Code)
import Replumb.Code qualified as Code
import Replumb.Documentation (Documentation, Location)
import Replumb.Exception qualified as Exception
import Replumb.Generation qualified as Generation
import Replumb.Haskell (Expression (..), Name (..), TypeExpression (..))
import Replumb.Internal.Completion.Cache qualified as Cache
import Replumb.Internal.Completion.Lexer qualified as Lexer
import Replumb.Internal.Diagnostic.Compact qualified as Compact
import Replumb.Internal.Documentation qualified as Documentation
import Replumb.Internal.Memory qualified as Memory
import Replumb.Internal.ProcessOutput qualified as ProcessOutput
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.REPL.Deriving qualified as Deriving
import Replumb.Internal.REPL.Extensions qualified as Extensions
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.Internal.REPL.Load qualified as Load
import Replumb.Internal.REPL.Names qualified as Names
import Replumb.Internal.REPL.Native qualified as Native
import Replumb.Internal.REPL.Remedy qualified as Remedy
import Replumb.Internal.REPL.Types qualified as Types
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.Internal.Search.Index qualified as Index
import Replumb.Internal.Session qualified as Session
import Replumb.Match (Match)
import Replumb.Message qualified as Message
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Part qualified as Part
import Replumb.REPL.Statement qualified as Statement
import Replumb.Wire (Display)
import System.Directory qualified as Directory
import System.FilePath qualified as FilePath
import System.IO.Unsafe qualified as Unsafe
import System.Mem qualified as Mem
import Type.Reflection qualified as Reflection
import Unsafe.Coerce qualified as Unsafe

-- | What a host says of its REPLs. @host@ is the monad of its statements.
data Configuration host = Configuration
    { hostMonad :: TH.Name
    -- ^ The type constructor of @host@, which a statement of that type runs in.
    , language :: Text.Text
    , extensions :: [Text.Text]
    , flags :: [Text.Text]
    -- ^ Other GHC flags, such as those that choose the modules the code sees.
    }

-- | For a host with no monad of its own: statements run in IO, and the language is replumb's own.
ioConfiguration :: Configuration IO
ioConfiguration =
    Configuration
        { hostMonad = ''IO
        , language = "GHC2024"
        , extensions =
            [ "BlockArguments"
            , "DerivingVia"
            , "DuplicateRecordFields"
            , "ImportQualifiedPost"
            , "LexicalNegation"
            , "MultiWayIf"
            , "NamedFieldPuns"
            , "NoFieldSelectors"
            , "OverloadedLabels"
            , "OverloadedRecordDot"
            , "OverloadedStrings"
            , "QuasiQuotes"
            , "RecordWildCards"
            , "TemplateHaskell"
            ]
        , flags = []
        }

-- | How many times a generation has replaced the scope, which a statement that started before one looks at to know that what it would bind is no longer wanted; and the session of the host's window that this value is for ('newSession'): everything but its directory, environment, scopes, terminal and output is shared by all of a REPL's sessions. What GHC has of the scope is made from what it started with.
data REPL host = REPL
    { configuration :: Configuration host
    , requests :: Chan.Chan REPLRequest
    , environment :: IORef.IORef (GHC.HscEnv -> GHC.HscEnv)
    , exports :: Unimported.Exports
    , completionCache :: Cache.Cache
    , scopes :: IORef.IORef Int
    , loaded :: IORef.IORef [FilePath]
    , session :: Session.Session
    , prepare :: Code -> IO ()
    }

-- | The REPL with the action run on each code before it is compiled, on one that a statement runs ('Asking') too.
preparing :: (Code -> IO ()) -> REPL host -> REPL host
preparing prepare repl = repl{prepare}

-- | The statement that asks.
data Asking = Asking
    { input :: Text.Text
    -- ^ The input that it is of, as it was submitted: of a statement that another runs, the other's.
    , run :: Text.Text -> IO (Either REPLFailure.REPLFailure Statement.ExecResult)
    -- ^ Runs input as a part of it: what that binds stays, and its output is the statement's.
    }

-- | What GHC can say of the code in scope.
data Introspection = Introspection
    { typeOf :: Expression -> IO (Either REPLFailure.REPLFailure TypeExpression)
    -- ^ The type of an expression.
    , defaultedTypeOf :: Expression -> IO (Either REPLFailure.REPLFailure TypeExpression)
    -- ^ The type of an expression with its type variables defaulted, as GHCi's @:type +d@.
    , kindOf :: TypeExpression -> IO (Either REPLFailure.REPLFailure TypeExpression)
    -- ^ The kind of a type expression such as @Either Int@, as GHCi's @:kind@.
    , instancesOf :: TypeExpression -> IO (Either REPLFailure.REPLFailure [TypeExpression])
    -- ^ The instances GHC knows of a class or for a type, as their types.
    , locationOf :: Name -> IO (Either REPLFailure.REPLFailure (Maybe Location))
    -- ^ The module that defines a name, and the class or type that it belongs to; a module is in its parent module.
    , exportsOf :: Name -> IO (Either REPLFailure.REPLFailure [Name])
    -- ^ What a module exports, in the order of its export list.
    , modulesUnder :: Name -> IO (Either REPLFailure.REPLFailure [Name])
    -- ^ The modules visible to the session below a module name (@Data@ gives @Data.Char@ and the rest, not @Database@), sorted.
    , bindings :: IO (Either REPLFailure.REPLFailure [Name])
    -- ^ What the session has bound or declared.
    , unscope :: Name -> IO (Either REPLFailure.REPLFailure ())
    -- ^ 'unscope' of the REPL.
    , enable :: Extension -> IO (Either REPLFailure.REPLFailure ())
    -- ^ 'enable' of the REPL.
    , disable :: Extension -> IO (Either REPLFailure.REPLFailure ())
    -- ^ 'disable' of the REPL.
    , load :: FilePath -> IO (Either REPLFailure.REPLFailure ())
    -- ^ 'load' of the REPL.
    , reload :: IO (Either REPLFailure.REPLFailure ())
    -- ^ 'reload' of the REPL.
    , repeated :: IO (Either REPLFailure.REPLFailure ())
    -- ^ Has the statement that asks be a 'Statement.Setting', which a restart runs again.
    , imports :: IO (Either REPLFailure.REPLFailure [Name])
    -- ^ The modules the session's scope imports.
    , hoogle :: Text.Text -> IO (Either REPLFailure.REPLFailure [Match Name TypeExpression])
    -- ^ The names of every visible module that the query, a type or part of a name, finds, best first.
    , docOf :: Name -> IO (Either REPLFailure.REPLFailure [Documentation])
    -- ^ What a name is, once for each thing that has it.
    , docOfEveryInstance :: Name -> IO (Either REPLFailure.REPLFailure [Documentation])
    -- ^ 'docOf' with every instance that GHC knows of a type or class, not only those whose types are in scope, as GHCi's @:info!@.
    , documentationOf :: Name -> IO (Either REPLFailure.REPLFailure (Maybe Text.Text))
    -- ^ The documentation of a name or, for a module's name, of its header, as plain prose, if it has any: what a host describes it with.
    , onSession :: forall result. GHC.Ghc result -> IO (Either REPLFailure.REPLFailure result)
    -- ^ 'onSession' of the REPL, which is what the other queries are made of.
    , asking :: Maybe Asking
    -- ^ Nothing outside a statement.
    }

data REPLRequest where
    REPLRequest :: Session.Session -> IORef.IORef (GHC.HscEnv -> GHC.HscEnv) -> GHC.Ghc a -> MVar.MVar (Either REPLFailure.REPLFailure a) -> REPLRequest

-- | A REPL of the configuration, whose thread owns GHC. GHC runs without its signal handlers, which turn termination signals into exceptions thrown to the thread that called it, here the repl's own, so they would never stop the process; REPLs of one process take turns, as GHC's interpreter keeps state in globals of the RTS. A statement's interruption throws @Interrupt@ to the thread that runs it: GHC runs it in a thread of its own, to which the thread that started it passes on what it is thrown, as GHCi passes on Ctrl-C.
newREPL :: Configuration host -> IO (REPL host)
newREPL configuration = do
    Native.initialise
    requests <- Chan.newChan
    Monad.void (Concurrent.forkIO (serve configuration requests))
    session <- Directory.getCurrentDirectory >>= \directory -> Session.newSession (Just directory) Nothing
    inOwnUnit >>= withScope configuration requests session

withScope :: Configuration host -> Chan.Chan REPLRequest -> Session.Session -> (GHC.HscEnv -> GHC.HscEnv) -> IO (REPL host)
withScope configuration requests session initial = do
    environment <- IORef.newIORef initial
    exports <- Unimported.newExports
    completionCache <- Cache.newCache
    scopes <- IORef.newIORef 0
    loaded <- IORef.newIORef []
    pure REPL{configuration, requests, environment, exports, completionCache, scopes, loaded, session, prepare = mempty}

-- | Another session of the REPL, as 'newSession' gives, with a scope of its own, which is as the REPL's was when it started. The two don't see each other's names, and share the packages, their interfaces and the linker, which are nearly all that a REPL takes of memory. Their statements run at the same time, but are compiled one at a time.
newScope :: REPL host -> FilePath -> Map.Map String String -> IO (REPL host)
newScope repl directory environment = do
    session <- Session.newSession (Just directory) (Just environment)
    inOwnUnit >>= withScope repl.configuration repl.requests session

-- | The session with a scope of its own that is as this one's is now. The two share the modules of loaded files, so neither may load others.
copyScope :: REPL host -> IO (REPL host)
copyScope repl = IORef.readIORef repl.environment >>= withScope repl.configuration repl.requests repl.session

-- | As 'copyScope', without what input made or imported of this one's scope, and with the extensions as they were when the REPL started.
blankScope :: REPL host -> IO (REPL host)
blankScope repl = IORef.readIORef repl.environment >>= \environment -> withScope repl.configuration repl.requests repl.session (\started -> (environment started){GHC.hsc_IC = GHC.hsc_IC started})

-- The modules that a scope loads are of a unit of its own, as GHC tells modules apart by their names and units, and so does the linker, which all REPLs of the process share.
inOwnUnit :: IO (GHC.HscEnv -> GHC.HscEnv)
inOwnUnit = inUnit . ("scope-" <>) . show . Unique.hashUnique <$> Unique.newUnique

inUnit :: String -> GHC.HscEnv -> GHC.HscEnv
inUnit name env = GHC.hscSetFlags flags env{GHC.hsc_unit_env = GHC.ue_updateHomeUnitEnv (\home -> home{GHC.homeUnitEnv_home_unit = Just (GHC.DefiniteHomeUnit unit Nothing)}) unit (GHC.ue_renameUnitId (GHC.ue_current_unit units) unit units)}
  where
    unit = GHC.stringToUnitId name
    units = GHC.hsc_unit_env env
    flags = (GHC.hsc_dflags env){GHC.homeUnitId_ = unit}

serve :: Configuration host -> Chan.Chan REPLRequest -> IO ()
serve configuration requests = do
    first <- Chan.readChan requests
    Exception.try @Exception.SomeException (runGhcWithoutSignalHandlers (exclusively (configure configuration) >> GHC.getSession >>= \started -> answer started first >> answerAll started)) >>= \case
        Left exception -> do
            let refuse (REPLRequest _ _ _ reply) = Monad.void (MVar.tryPutMVar reply (Left (REPLFailure.ExceptionRaised exception)))
            refuse first
            Monad.forever (Chan.readChan requests >>= refuse)
        Right never -> Void.absurd never
  where
    answerAll :: GHC.HscEnv -> GHC.Ghc Void.Void
    answerAll started = Monad.forever (MonadIO.liftIO (Chan.readChan requests) >>= answer started)

runGhcWithoutSignalHandlers :: GHC.Ghc a -> IO a
runGhcWithoutSignalHandlers action = do
    session <- IORef.newIORef (error "runGhcWithoutSignalHandlers: no session yet")
    GHC.unGhc (GHC.initGhcMonad (Just GHC.Paths.libdir) >> GHC.withCleanupSession action) (GHC.Session session)

-- The scope of the request is GHC's session while it is answered.
answer :: GHC.HscEnv -> REPLRequest -> GHC.Ghc ()
answer started (REPLRequest session environment action reply) = do
    context <- MonadIO.liftIO (Session.snapshot session Nothing Nothing Nothing)
    scope <- MonadIO.liftIO (($ started) <$> IORef.readIORef environment)
    GHC.setSession scope
    outcome <- Catch.try (exclusively (GHC.reifyGhc \ghcSession -> Session.withContext context (GHC.reflectGhc action ghcSession)))
    answered <- case outcome of
        Left exception -> pure (Left (REPLFailure.failure exception))
        Right result -> pure (Right result)
    GHC.getSession >>= MonadIO.liftIO . IORef.writeIORef environment . const
    MonadIO.liftIO (MVar.putMVar reply answered)

data Interrupt = Interrupt
    deriving (Show)

instance Exception.Exception Interrupt where
    toException = Exception.asyncExceptionToException
    fromException = Exception.asyncExceptionFromException

-- | It took so many bytes.
newtype Exhausting = Exhausting Integer
    deriving (Show)

instance Exception.Exception Exhausting where
    displayException (Exhausting bytes) = Text.unpack (Message.exhausting bytes)

exclusively :: GHC.Ghc a -> GHC.Ghc a
exclusively action =
    Catch.bracket
        (MonadIO.liftIO (MVar.takeMVar turn))
        (\number -> GHC.getSession >>= MonadIO.liftIO . MVar.putMVar turn . max number . GHC.ic_mod_index . GHC.hsc_IC)
        (\number -> GHC.modifySession (\env -> env{GHC.hsc_IC = (GHC.hsc_IC env){GHC.ic_mod_index = number}}) >> action)

-- The number of the next module that input is compiled as. No two of the process may be equal: GHC would take their names for the same, and so would the linker.
turn :: MVar.MVar Int
turn = Unsafe.unsafePerformIO (MVar.newMVar 1)
{-# NOINLINE turn #-}

-- | Another session of the REPL, which a host's window is: its own directory, environment (the one commands start from, in place of the process's), scopes, terminal and output. GHC's scope is shared: what one session defines, imports or binds is in the others', and a generation loaded in any is loaded in all.
newSession :: REPL host -> FilePath -> Map.Map String String -> IO (REPL host)
newSession repl directory environment = do
    session <- Session.newSession (Just directory) (Just environment)
    pure repl{session}

-- | Runs the action as a statement of the REPL would: in the REPL's directory, which 'Replumb.Files.cd' of the action changes for the statements after it, with the scopes and the terminal of the REPL ("Replumb.Scope", 'Replumb.Command.useTerminal'). The action runs in the calling thread, and a thread it starts with 'Replumb.Async.async' has the same.
inSession :: REPL host -> IO a -> IO a
inSession repl action = Session.snapshot repl.session Nothing Nothing Nothing >>= (`Session.withContext` action)

-- | Runs the action, which may start statements ('execStatement') in the calling thread, with their output going to the sink as it is written (and replumb's commands that colour their output only when asked, git's, asking for colours if the sink draws them): what a statement writes with replumb's own output functions, what a streamed command prints, and what the process writes to its standard streams while it is the only statement running ('captureProcessOutput'). Without it, a statement's output goes to the process's streams.
withOutput :: REPL host -> Session.Sink -> IO a -> IO a
withOutput repl sink action = Session.snapshot repl.session Nothing Nothing (Just sink) >>= (`Session.withContext` action)

-- | Where output goes that was written to the process's standard streams by a thread that no statement started, or by a statement that has no sink, of this session, once 'withProcessOutput' has them.
strayOutput :: REPL host -> Session.Sink -> IO ()
strayOutput repl = IORef.writeIORef repl.session.stray . Just

-- | A sink that gives the function each text as it is written, a character split between two writes being one, and each value as text, for the statement of a number.
textSink :: Int -> (Session.Stream -> Text.Text -> IO ()) -> IO Session.Sink
textSink identity printed = do
    decoders <- traverse (\stream -> (stream,) <$> IORef.newIORef (Text.Encoding.streamDecodeUtf8With Text.Encoding.lenientDecode ByteString.empty)) [Session.Standard, Session.Error]
    let write stream bytes = Foldable.for_ (lookup stream decoders) \decoder -> do
            Text.Encoding.Some text _ _ <- IORef.atomicModifyIORef' decoder (\(Text.Encoding.Some _ _ continue) -> let next = continue bytes in (next, next))
            Monad.unless (Text.null text) (printed stream text)
    pure Session.Sink{write, value = printed Session.Value . Session.valueText, colours = True, identity}

-- | Runs the action with the process's standard output and error taken over for the statements of every session: what a statement writes to them (@putStrLn@) goes to its 'withOutput' sink, whichever session it is in, and what a thread that no statement started writes goes to this session's 'strayOutput', or to the descriptors as they were if nothing was chosen. For a process whose own output is not drawn on, or that drew on a copy of it: a host's, once.
withProcessOutput :: REPL host -> IO a -> IO a
withProcessOutput repl = ProcessOutput.capture repl.session

-- | Writes the index that 'Replumb.Introspection.hoogle' searches to the file, made from the interfaces of the modules the session sees, which takes seconds: a builder does it once for a generation (`Replumb.Generation.searchIndexFile`), which a host that loads the generation then reads instead.
saveSearchIndex :: REPL host -> FilePath -> IO (Either REPLFailure.REPLFailure ())
saveSearchIndex repl path = runOnREPLThread repl (Unimported.primeExports repl.exports) >>= traverse (LazyByteString.writeFile path . Index.encode)

search :: REPL host -> Text.Text -> IO (Either REPLFailure.REPLFailure [Match Name TypeExpression])
search repl query =
    Unimported.primedExports repl.exports >>= maybe (runOnREPLThread repl (Unimported.primeExports repl.exports)) (pure . Right) >>= traverse \index -> do
        let found = map snd (Index.search index query)
        found <$ Exception.evaluate (length found)

-- | Runs GHC code on the REPL's thread, against its session: what a host asks of GHC that 'Introspection' doesn't, such as the names in scope.
onSession :: REPL host -> GHC.Ghc a -> IO (Either REPLFailure.REPLFailure a)
onSession = runOnREPLThread

runOnREPLThread :: REPL host -> GHC.Ghc a -> IO (Either REPLFailure.REPLFailure a)
runOnREPLThread repl action = enqueue repl action >>= either (fmap Left . withRemedies repl) (pure . Right)

withRemedies :: REPL host -> REPLFailure.REPLFailure -> IO REPLFailure.REPLFailure
withRemedies repl failure = case failure of
    REPLFailure.GhcRejected _ messages | missing@(_ : _) <- Compact.missingNames messages -> either (const failure) (`REPLFailure.GhcRejected` messages) <$> enqueue repl (Remedy.remedies repl.exports missing)
    REPLFailure.ItemFailed item line source inner -> REPLFailure.ItemFailed item line source <$> withRemedies repl inner
    _ -> pure failure

enqueue :: REPL host -> GHC.Ghc a -> IO (Either REPLFailure.REPLFailure a)
enqueue repl action = do
    reply <- MVar.newEmptyMVar
    Chan.writeChan repl.requests (REPLRequest repl.session repl.environment action reply)
    MVar.takeMVar reply

heldBy :: REPL host -> GHC.Ghc a -> IO a
heldBy repl action = runOnREPLThread repl (Catch.try @_ @Exception.SomeException action) >>= either Exception.throwIO (either Exception.throwIO pure)

-- | The flags of the session, which compiling the RC file elsewhere shares: the language, the plugin of "Replumb.Internal.Rewrite", which the RC file needs, and dynamic linking, as a host is linked, so that only the interface files of dynamic libraries (@.dyn_hi@) are read.
ghcFlags :: Configuration host -> [Text.Text]
ghcFlags configuration = map ("-X" <>) (configuration.language : configuration.extensions) <> ["-dynamic", "-fplugin=Replumb.Internal.Rewrite"] <> configuration.flags

configure :: Configuration host -> GHC.Ghc ()
configure configuration = do
    logger <- GHC.getLogger
    dynFlags <- GHC.getSessionDynFlags
    (parsedFlags, unknown, _) <- GHC.parseDynamicFlags logger dynFlags (map (GHC.noLoc . Text.unpack) (ghcFlags configuration <> keepingUnfoldings))
    Monad.unless (null unknown) (Catch.throwM (GHC.CmdLineError ("unknown flags: " <> unwords (map GHC.unLoc unknown))))
    GHC.setSessionDynFlags
        (GHC.gopt_set parsedFlags{GHC.backend = GHC.interpreterBackend, GHC.ghcLink = GHC.LinkInMemory, GHC.importPaths = []} GHC.Opt_Haddock)
    GHC.getInteractiveDynFlags >>= GHC.setInteractiveDynFlags . Extensions.interactiveFlags
    Imports.setImports baseImports
    defaultTypes
  where
    -- An interface is read once, and optimised modules need the unfoldings in it. GHC drops them for the interpreter unless it may optimise.
    keepingUnfoldings = ["-fno-unoptimized-core-for-interpreter", "-fno-ignore-interface-pragmas"]

-- | Starts the session's scope afresh from a generation: its package database, with its configuration module in scope as an import. A generation that fails leaves the repl as it was.
loadGeneration :: REPL host -> Generation.Generation -> IO (Either REPLFailure.REPLFailure ())
loadGeneration repl generation = do
    loaded <- loadingScope repl generation
    indexed <- Directory.doesFileExist index
    Monad.when (Either.isRight loaded && indexed) (Unimported.installExports repl.exports (Index.decode <$> ByteString.readFile index))
    pure loaded
  where
    index = Generation.searchIndexFile generation

loadingScope :: REPL host -> Generation.Generation -> IO (Either REPLFailure.REPLFailure ())
loadingScope repl generation = replacingScope repl do
    imports <- GHC.getContext
    dynFlags <- GHC.getSessionDynFlags
    let others = [flag | flag <- GHC.packageDBFlags dynFlags, not (isGenerationDatabase flag)]
        exposed = [flag | flag <- GHC.packageFlags dynFlags, not (isGenerationPackage flag)] <> [GHC.ExposePackage "-package rc" (GHC.PackageArg "rc") (GHC.ModRenaming True [])]
    rereadPackages dynFlags{GHC.packageFlags = exposed, GHC.packageDBFlags = others <> [GHC.PackageDB (GHC.PkgDbPath (Generation.packageDatabase generation))]}
    GHC.modifySession \env -> env{GHC.hsc_IC = (GHC.emptyInteractiveContext (Extensions.interactiveFlags dynFlags)){GHC.ic_mod_index = GHC.ic_mod_index (GHC.hsc_IC env)}}
    moduleImports <- importsOfSource (Generation.sourceFile generation)
    Imports.setImports (foldr Imports.including [import_ | import_@GHC.IIDecl{} <- imports] (GHC.simpleImportDecl (GHC.mkModuleName (Text.unpack Generation.moduleName)) : moduleImports))
    defaultTypes
    pure (Right ())
  where
    isGenerationDatabase = \case
        GHC.PackageDB (GHC.PkgDbPath path) -> path == Generation.packageDatabase (Generation.Generation (FilePath.takeDirectory path))
        _ -> False
    isGenerationPackage = \case
        GHC.ExposePackage _ (GHC.PackageArg "rc") _ -> True
        _ -> False

baseImports :: [GHC.InteractiveImport]
baseImports =
    [ GHC.IIDecl (GHC.simpleImportDecl (GHC.mkModuleName "Replumb.Prelude"))
    , GHC.IIDecl (GHC.simpleImportDecl GHC.pRELUDE_NAME){GHC.ideclQualified = GHC.QualifiedPre}
    , qualifiedAs "Text" "Data.Text"
    , qualifiedAs "Text" "Replumb.Text.IO"
    , qualifiedAs "Text.IO" "Replumb.Text.IO"
    ]
  where
    qualifiedAs alias name = GHC.IIDecl (GHC.simpleImportDecl (GHC.mkModuleName name)){GHC.ideclQualified = GHC.QualifiedPre, GHC.ideclAs = Just (GHC.noLocA (GHC.mkModuleName alias))}

-- | The types of what a statement leaves open: numbers, text, and a JSON value for what is decoded from one. They are declared at once, as each input with such a declaration replaces all of them.
defaultTypes :: GHC.Ghc ()
defaultTypes =
    Imports.withImports [GHC.IIDecl (GHC.simpleImportDecl (GHC.mkModuleName "Replumb.Internal.Defaults")){GHC.ideclQualified = GHC.QualifiedPre}] $
        Monad.void (GHC.runDecls "default (Integer, Double, Text.Text)\ndefault Replumb.Internal.Defaults.FromJSON (Replumb.Internal.Defaults.Value)")

importsOfSource :: FilePath -> GHC.Ghc [GHC.ImportDecl GHC.GhcPs]
importsOfSource path = do
    dynFlags <- GHC.getSessionDynFlags
    buffer <- MonadIO.liftIO (GHC.hGetStringBuffer path)
    case GHC.unP GHC.parseHeader (GHC.initParserState (GHC.initParserOpts dynFlags) buffer (GHC.mkRealSrcLoc (GHC.mkFastString path) 1 1)) of
        GHC.POk _ header -> pure (map GHC.unLoc (GHC.hsmodImports (GHC.unLoc header)))
        GHC.PFailed _ -> Catch.throwM (GHC.ProgramError ("the imports of " <> path <> " can't be read"))

-- | The value of the expression, with the modules imported as well as what is in scope, which the type checker insists is of the type that the check function takes and gives.
evaluate :: Introspection -> [Text.Text] -> TH.Name -> Code -> IO (Either REPLFailure.REPLFailure value)
evaluate Introspection{onSession = onAskersSession} modules check code =
    Monad.join <$> onAskersSession do
        Imports.withImports [GHC.IIDecl (GHC.simpleImportDecl (GHC.mkModuleName (Text.unpack name))) | name <- modules] $ withBindingTypes code do
            REPLFailure.attempt do
                parsed <- GHC.parseExpr (Text.unpack (Code.expression code))
                Right . Unsafe.unsafeCoerce <$> GHC.compileParsedExpr (GHC.nlHsApp (GHC.nlHsVar (Bridge.original check)) (GHC.nlHsPar parsed))

replacingScope :: REPL host -> GHC.Ghc (Either REPLFailure.REPLFailure result) -> IO (Either REPLFailure.REPLFailure result)
replacingScope repl scope =
    Monad.join <$> enqueue repl do
        rollingBack (Load.unloadModules >> scope) >>= \case
            Left why -> pure (Left why)
            Right result -> do
                MonadIO.liftIO (IORef.writeIORef repl.loaded [] >> IORef.modifyIORef' repl.scopes (+ 1) >> Unimported.forgetExports repl.exports >> Cache.forget repl.completionCache)
                pure (Right result)

rollingBack :: GHC.Ghc (Either REPLFailure.REPLFailure result) -> GHC.Ghc (Either REPLFailure.REPLFailure result)
rollingBack action = do
    before <- GHC.getSession
    loader <- MonadIO.liftIO (GHC.getLoaderState (GHC.hscInterp before))
    outcome <- REPLFailure.attempt action
    Monad.when (Either.isLeft outcome) do
        GHC.modifySession \env -> before{GHC.hsc_IC = (GHC.hsc_IC before){GHC.ic_mod_index = GHC.ic_mod_index (GHC.hsc_IC env)}}
        MonadIO.liftIO (setLoaderState (GHC.hscInterp before) loader)
    pure outcome

setLoaderState :: GHC.Interp -> Maybe GHC.LoaderState -> IO ()
setLoaderState interp loader = MVar.modifyMVar_ (GHC.loader_state (GHC.interpLoader interp)) (const (pure loader))

-- | Runs a statement, which the host's runner given the REPL's queries runs if it is in the host's monad, and interrupts it once the transaction ends; each item of it that ran is given to the action, in order, as soon as what it bound is in scope, those before an item that failed too, with what it made ('Statement.Ran'). The statement's output, if it goes to a sink, has a line for each name that hides an import's from then on. The session is held to compile the statement and to add what it bound, not while it runs. A statement that is running when a generation is loaded fails when it ends, and what it bound is not added: the scope is not the one it was compiled in.
execStatement :: REPL host -> (Introspection -> Bridge.Runner host) -> (Statement.Ran -> IO ()) -> STM.STM () -> Code -> IO (Either REPLFailure.REPLFailure Statement.ExecResult)
execStatement repl hostRunner ran interruption submitted = do
    output <- (>>= (.output)) <$> Session.current
    execWithin ((.value) <$> output) submitted.text repl hostRunner ran interruption submitted

execWithin :: Maybe (Display -> IO ()) -> Text.Text -> REPL host -> (Introspection -> Bridge.Runner host) -> (Statement.Ran -> IO ()) -> STM.STM () -> Code -> IO (Either REPLFailure.REPLFailure Statement.ExecResult)
execWithin early input repl hostRunner ran interruption submitted = do
    repl.prepare submitted
    output <- (>>= (.output)) <$> Session.current
    settingMade <- IORef.newIORef False
    boundWithin <- IORef.newIORef []
    let
        -- The interruption reaches what the statement runs by way of the statement.
        runWithin text = do
            outcome <- execWithin Nothing input repl hostRunner ran STM.retry (Code.plain text)
            outcome <$ Foldable.for_ outcome \result -> IORef.modifyIORef' boundWithin (<> result.bound)
        asked = (markingSettings settingMade (introspection repl)){asking = Just Asking{input, run = runWithin}}
        Bridge.Runner run = hostRunner asked
        code = submitted{Code.text = Text.pack (Lexer.tidy (Text.unpack submitted.text))}
        context = Session.snapshot repl.session (Just (Bridge.erase (Bridge.Runner (Exception.reportPlainly . run)))) (Just (Unsafe.unsafeCoerce asked)) output
        host = Statement.Host{monad = repl.configuration.hostMonad, context, interruptible = interruptedBy interruption, early, settingMade, loadSource = \name source -> loadSource repl name source >>= either Exception.throwIO pure}
    started <- IORef.readIORef repl.scopes
    let sameScope :: GHC.Ghc a -> IO a
        sameScope ghc = heldBy repl do
            now <- MonadIO.liftIO (IORef.readIORef repl.scopes)
            Monad.when (now /= started) (Catch.throwM REPLFailure.ScopeReplaced)
            ghc
        execute :: (forall a. GHC.Ghc a -> IO a) -> Text.Text -> IO Statement.ExecResult
        execute locked = Statement.execute locked host (\given -> mapM_ (\sink -> mapM_ (tell sink) given.hides) output >> ran given)
        tell sink hidden = sink.write Session.Error (Text.Encoding.encodeUtf8 (Message.nowHides hidden.name hidden.qualified <> "\n"))
    outcome <-
        Exception.try @Exception.SomeException $
            if null code.bindings
                then execute sameScope code.text
                else
                    heldBy repl (Statement.endOfInput code.text) >>= \case
                        Statement.SingleExpression -> execute (sameScope . withBindingTypes code) (Code.expression code)
                        Statement.BlockEndingInExpression -> execute (sameScope . withBindingTypes code) (Code.block code)
                        Statement.NoExpression -> execute (sameScope . withBindingTypes code) (Code.bindingStatements code) >> execute sameScope code.text
    interrupted <- STM.atomically ((True <$ interruption) <|> pure False)
    -- what it had made is given back, which may be most of the memory: its code is let go of once a collection has found it unused, and then what that held
    Monad.when (interrupted || Maybe.isJust (Either.either Exception.fromException (const Nothing) outcome :: Maybe Exhausting)) (Monad.void (Concurrent.forkIO (Monad.replicateM_ 3 (Concurrent.threadDelay 200_000 >> Mem.performMajorGC))))
    case outcome of
        Right Statement.ExecResult{bound, shown} -> (\within -> Right Statement.ExecResult{bound = within <> bound, shown}) <$> IORef.readIORef boundWithin
        Left _ | interrupted -> pure (Left REPLFailure.Interrupted)
        Left exception
            | Just (Exception.SomeAsyncException _) <- Exception.fromException exception -> Exception.throwIO exception
            | otherwise -> Left <$> withRemedies repl (REPLFailure.failure exception)

-- | Stops the action once the transaction ends, or once it has taken half of the memory that was left. Of actions that run at the same time none knows which of them took it.
interruptedBy :: STM.STM () -> IO a -> IO a
interruptedBy interruption action = do
    caller <- Concurrent.myThreadId
    Exception.bracket (Async.async (Async.race_ (STM.atomically interruption >> Concurrent.throwTo caller Interrupt) (Memory.untilHalfIsTaken >>= Concurrent.throwTo caller . Exhausting))) Async.uninterruptibleCancel (\_ -> action)

-- | Binds a host value to the name, at its type, as GHCi binds @it@: later statements use it, a binding of the name again replaces it, and loading a generation discards it. Its type is named by its constructors' modules, which the REPL must have.
bind :: forall a host. (Typeable a) => REPL host -> Name -> a -> IO (Either REPLFailure.REPLFailure ())
bind repl Name{text = variable} value = handingOver repl mempty value "handedOver" Code.Binding{Code.variable, Code.typeName, Code.modules, Code.bytes = ""} mempty
  where
    (typeName, modules) = Code.describe (Reflection.typeRep @a)

-- | Binds the variable to its value again, and gives the action what that made. The types are those that the value was serialised with derived instances of.
rebind :: REPL host -> Part.Shown -> Code.Binding -> (Statement.Ran -> IO ()) -> IO (Either REPLFailure.REPLFailure ())
rebind repl derived binding = handingOver repl derived binding.bytes "handedOverBytes" binding

handingOver :: REPL host -> Part.Shown -> handed -> Text.Text -> Code.Binding -> (Statement.Ran -> IO ()) -> IO (Either REPLFailure.REPLFailure ())
handingOver repl derived handed taking binding ran = runOnREPLThread repl do
    let code = Code.Code{Code.text = binding.variable <> " <- (Replumb.Internal.REPL.Bridge." <> taking <> " :: IO (" <> binding.typeName <> "))", Code.bindings = [binding{Code.modules = "Replumb.Internal.REPL.Bridge" : binding.modules, Code.bytes = ""}]}
    session <- GHC.reifyGhc pure
    MonadIO.liftIO (Bridge.handOver handed)
    settingMade <- MonadIO.liftIO (IORef.newIORef False)
    let host = Statement.Host{monad = repl.configuration.hostMonad, context = Session.snapshot repl.session (Just (Bridge.erase (Bridge.Runner id))) Nothing Nothing, interruptible = id, early = Nothing, settingMade, loadSource = \_ _ -> pure ()}
    withBindingTypes code do
        types <- if Map.null derived then pure [] else GHC.typeKind False (Text.unpack binding.typeName) >>= Deriving.lacking . fst
        Deriving.derived (filter wasDerived types) (MonadIO.liftIO (Monad.void (Statement.execute (`GHC.reflectGhc` session) host ran code.text)))
  where
    wasDerived constructor = Map.isSubmapOfBy Set.isSubsetOf (Part.byOrigin [GHC.getName constructor]) derived

typeQuery :: GHC.TcRnExprMode -> Expression -> GHC.Ghc TypeExpression
typeQuery mode (Expression code) = withBindingTypes code do
    parsed <- GHC.parseExpr source
    Unimported.importingQualifiers parsed (GHC.exprType mode source >>= fmap TypeExpression . Types.render . GHC.ppr)
  where
    source = Text.unpack (Code.expression code)

withBindingTypes :: Code -> GHC.Ghc a -> GHC.Ghc a
withBindingTypes code action = do
    hidden <-
        concat <$> Monad.forM code.bindings \Code.Binding{typeName, modules} ->
            concat <$> Monad.forM modules \module_ ->
                Catch.try (GHC.findQualifiedModule GHC.NoPkgQual (GHC.mkModuleName (Text.unpack module_))) >>= \case
                    Right _ -> pure []
                    Left (_ :: Exception.SomeException) -> do
                        defining <- Imports.hiddenModules module_
                        types <- concat <$> sequence [typeIn found name | found <- defining, name <- namesIn module_ typeName]
                        if null types then Catch.throwM (REPLFailure.TypeUnavailable typeName module_) else pure [(module_, types)]
    Imports.withQualified (filter (`notElem` map fst hidden) (Foldable.toList (Code.modulesNeeded code))) (Imports.withOriginals (concatMap snd hidden) action)
  where
    namesIn module_ typeName = List.nub (Maybe.mapMaybe (Text.stripPrefix (module_ <> ".")) (Text.split (`elem` (" ()" :: String)) typeName))
    typeIn module_ name = do
        cache <- GHC.hsc_NC <$> GHC.getSession
        original <- MonadIO.liftIO (GHC.lookupNameCache cache module_ (GHC.mkTcOcc (Text.unpack name)))
        either (\(_ :: Exception.SomeException) -> []) Foldable.toList <$> Catch.try (GHC.lookupName original)

kindQuery :: TypeExpression -> GHC.Ghc TypeExpression
kindQuery (TypeExpression name) = do
    session <- GHC.getSession
    parsed <- MonadIO.liftIO (GHC.runInteractiveHsc session (GHC.hscParseType (Text.unpack name)))
    Unimported.importingQualifiers parsed (GHC.typeKind False (Text.unpack name) >>= fmap TypeExpression . Types.render . GHC.ppr . snd)

instancesQuery :: TypeExpression -> GHC.Ghc [TypeExpression]
instancesQuery (TypeExpression name) = do
    names <- GHC.parseName (Text.unpack name)
    map TypeExpression . List.sort . List.nub . concat <$> traverse (Documentation.instancesOf Documentation.InScope) (Foldable.toList names)

-- | Takes a module, a value or a type out of the session's scope ('Replumb.Internal.REPL.Names.unscope' says what that does and doesn't free). A name that is none of these in the session is refused with 'REPLFailure.NothingToUnscope'.
unscope :: REPL host -> Name -> IO (Either REPLFailure.REPLFailure ())
unscope repl = runOnREPLThread repl . Names.unscope

-- | Turns a language extension on, with those it implies, for the statements and declarations that follow.
enable :: REPL host -> Extension -> IO (Either REPLFailure.REPLFailure ())
enable repl = runOnREPLThread repl . Extensions.enable

-- | Compiles the file to optimised object code as a module of the session, with the files loaded before it, and imports it into the scope; loading a file again replaces its module. A file that doesn't compile fails with GHC's messages, and leaves the session as it was.
load :: REPL host -> FilePath -> IO (Either REPLFailure.REPLFailure ())
load repl relative = do
    path <- Session.resolve relative
    known <- IORef.readIORef repl.loaded
    loadingAll repl (known <> [path | path `notElem` known])

-- A module that input holds is loaded from a file, in place of the one of its name.
loadSource :: REPL host -> GHC.ModuleName -> Text.Text -> IO (Either REPLFailure.REPLFailure ())
loadSource repl name source = do
    known <- IORef.readIORef repl.loaded
    runOnREPLThread repl (Load.sourceFile name known) >>= either (pure . Left) \(path, replaced) -> do
        before <- Directory.doesFileExist path >>= \there -> if there then Just <$> ByteString.readFile path else pure Nothing
        Directory.createDirectoryIfMissing True (FilePath.takeDirectory path)
        ByteString.writeFile path (Text.Encoding.encodeUtf8 source)
        result <- loadingAll repl (filter (`notElem` path : replaced) known <> [path])
        Monad.when (Either.isLeft result) (Foldable.traverse_ (ByteString.writeFile path) before)
        pure result

loadingAll :: REPL host -> [FilePath] -> IO (Either REPLFailure.REPLFailure ())
loadingAll repl paths = do
    result <- loading repl paths
    result <$ Monad.when (Either.isRight result) (IORef.writeIORef repl.loaded paths)

-- | Compiles the files that 'load' has loaded again, as they are now.
reload :: REPL host -> IO (Either REPLFailure.REPLFailure ())
reload repl = IORef.readIORef repl.loaded >>= loading repl

-- | The files that 'load' has loaded, in the order that they were first.
loadedFiles :: REPL host -> IO [FilePath]
loadedFiles repl = IORef.readIORef repl.loaded

loading :: REPL host -> [FilePath] -> IO (Either REPLFailure.REPLFailure ())
loading repl paths = Monad.join <$> runOnREPLThread repl (rollingBack (Right <$> Load.loadModules paths))

-- | GHC keeps the databases it has read unless it is made to forget them.
rereadPackages :: GHC.DynFlags -> GHC.Ghc ()
rereadPackages dynFlags = do
    GHC.modifySession (GHC.hscUpdateHUG (GHC.unitEnv_map (\home -> home{GHC.homeUnitEnv_unit_dbs = Nothing})))
    GHC.setSessionDynFlags dynFlags

-- | Turns a language extension off.
disable :: REPL host -> Extension -> IO (Either REPLFailure.REPLFailure ())
disable repl = runOnREPLThread repl . Extensions.disable

markingSettings :: IORef.IORef Bool -> Introspection -> Introspection
markingSettings made queries = queries{unscope = marking . queries.unscope, enable = marking . queries.enable, disable = marking . queries.disable, load = marking . queries.load, reload = marking queries.reload, repeated = marking queries.repeated}
  where
    marking action = action >>= \result -> result <$ Monad.when (Either.isRight result) (IORef.writeIORef made True)

-- | The queries, asked of the REPL's thread.
introspection :: REPL host -> Introspection
introspection repl =
    Introspection
        { typeOf = runOnREPLThread repl . typeQuery GHC.TM_Inst
        , defaultedTypeOf = runOnREPLThread repl . typeQuery GHC.TM_Default
        , kindOf = runOnREPLThread repl . kindQuery
        , instancesOf = runOnREPLThread repl . instancesQuery
        , locationOf = runOnREPLThread repl . Names.locationOf
        , exportsOf = runOnREPLThread repl . Names.exportsOf
        , modulesUnder = runOnREPLThread repl . Names.modulesUnder
        , bindings = runOnREPLThread repl Names.bindings
        , unscope = unscope repl
        , enable = enable repl
        , disable = disable repl
        , load = load repl
        , reload = reload repl
        , repeated = pure (Right ())
        , imports = runOnREPLThread repl Names.imports
        , hoogle = search repl
        , docOf = runOnREPLThread repl . Names.docOf Documentation.InScope
        , docOfEveryInstance = runOnREPLThread repl . Names.docOf Documentation.Every
        , documentationOf = runOnREPLThread repl . Names.documentationOf
        , onSession = onSession repl
        , asking = Nothing
        }
