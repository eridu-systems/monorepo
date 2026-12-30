-- | An app's configuration is the user's RC module, @rc.hs@, loaded by 'loadRC'. It is built into a replumb generation ("Replumb.Generation"), its package database and the module in it, in scope of the interpreter behind the app's minibuffer. 'watchRC' tells when the file changes, to load it again.
module Hekhal.Internal.Config (
    Locations (..),
    buildRC,
    buildIndexedRC,
    loadRC,
    locations,
    rcMain,
    watchRC,
) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Char qualified as Char
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.IO qualified as Text.IO
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Monad (HekhalM)
import Replumb.Generation (Generation (..))
import Replumb.Generation qualified as Generation
import Replumb.Generation.Build qualified as Build
import Replumb.Haskell (Name (..), Namespace (..))
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FSNotify qualified as FSNotify
import System.FilePath qualified as FilePath
import System.IO.Error qualified as IOError
import System.Posix.Process qualified as Posix
import System.Posix.Signals qualified as Signals
import System.Posix.Temp qualified as Posix.Temp
import Text.Read (readMaybe)

-- | Where the RC module is, where generations are built, and the prebuilt generation of the module, if the program has one: read from the environment once, when the program starts, because a window replaces its process's environment with its client's while the interpreter is still loading.
data Locations = Locations {rc :: FilePath, store :: FilePath, prebuilt :: Maybe FilePath}

-- | The locations the environment names now: the RC module is the file given, or @$XDG_CONFIG_HOME/hekhal/rc.hs@, whether or not there is one, generations are built under the state home, and @HEKHAL_GENERATION@ names the prebuilt one.
locations :: Maybe FilePath -> IO Locations
locations given = Locations <$> maybe ((FilePath.</> "rc.hs") <$> Directory.getXdgDirectory Directory.XdgConfig "hekhal") Directory.makeAbsolute given <*> ((FilePath.</> "generations") <$> Directory.getXdgDirectory Directory.XdgState "hekhal") <*> Environment.lookupEnv "HEKHAL_GENERATION"

-- | The generation of the RC module's source, built in the directory.
buildRC :: FilePath -> Text -> IO (Either REPLFailure.REPLFailure Generation)
buildRC directory source = Build.build REPL.ioConfiguration directory source Map.empty ["Data.Text"] "\"\""

-- | 'buildRC' and the generation's search index (`Replumb.Generation.Build.indexSearch`), which takes seconds: for the generation that a Nix build makes once, so that no server reads the interfaces of every module when a window first searches. A generation that 'loadRC' builds as the file changes has none, and is searched after the first search reads the interfaces.
buildIndexedRC :: FilePath -> Text -> IO (Either REPLFailure.REPLFailure Generation)
buildIndexedRC directory source =
    buildRC directory source >>= \case
        Left failure -> pure (Left failure)
        Right generation -> (generation <$) <$> Build.indexSearch REPL.ioConfiguration generation

-- | The user's RC module, if there is one, made the interpreter's, so that what it imports is in scope of the minibuffer. The prebuilt generation, if it was built from the module as it is, is the one loaded (a program built with Nix has built its own module's); otherwise it is built in a directory of this process in the store directory, which replaces the one that this process, or one that has ended, built before. A file that this process is writing is read once the writer has closed it.
loadRC :: Locations -> (Text -> IO ()) -> REPL.REPL IO -> IO (Either REPLFailure.REPLFailure ())
loadRC place report repl =
    Directory.doesFileExist place.rc >>= \case
        False -> pure (Right ())
        True -> do
            source <- readSource place.rc
            prebuilt <- maybe (pure Nothing) (builtFrom source . Generation) place.prebuilt
            case prebuilt of
                Just generation -> REPL.loadGeneration repl generation
                Nothing -> do
                    report (Message.buildingRC place.rc)
                    REPL.withOutput repl REPL.Sink{write = \_ bytes -> mapM_ report (Text.lines (Text.Encoding.decodeUtf8Lenient bytes)), value = const (pure ()), colours = False, identity = -1} (buildInStore place.store source) >>= \case
                        Left failure -> pure (Left failure)
                        Right built -> do
                            loaded <- REPL.loadGeneration repl built
                            either (const (Directory.removePathForcibly built.directory)) (const (removeSuperseded place.store built.directory)) loaded
                            pure loaded

readSource :: FilePath -> IO Text
readSource path =
    Exception.try @Exception.IOException (Text.IO.readFile path) >>= \case
        Left failure | IOError.isAlreadyInUseError failure -> Concurrent.threadDelay 10_000 >> readSource path
        Left failure -> Exception.throwIO failure
        Right source -> pure source

buildInStore :: FilePath -> Text -> IO (Either REPLFailure.REPLFailure Generation)
buildInStore store source = do
    Directory.createDirectoryIfMissing True store
    process <- Posix.getProcessID
    directory <- Posix.Temp.mkdtemp (store FilePath.</> show process <> "-")
    built <- buildRC directory source
    either (const (Directory.removePathForcibly directory)) (const (pure ())) built
    pure built

removeSuperseded :: FilePath -> FilePath -> IO ()
removeSuperseded store kept = do
    me <- Posix.getProcessID
    names <- Directory.listDirectory store
    Monad.forM_ names \name -> do
        stale <- maybe (pure False) (\owner -> if owner == me then pure True else not <$> alive owner) (readMaybe (takeWhile Char.isDigit name))
        Monad.when (stale && store FilePath.</> name /= kept) (Directory.removePathForcibly (store FilePath.</> name))
  where
    alive owner = either (const False) (const True) <$> Exception.try @Exception.IOException (Signals.signalProcess Signals.nullSignal owner)

builtFrom :: Text -> Generation -> IO (Maybe Generation)
builtFrom source generation =
    Exception.try @Exception.IOException (Text.IO.readFile (Generation.sourceFile generation)) <&> \case
        Right built | built == source -> Just generation
        _ -> Nothing

-- | Calls the action each time the RC module's file changes, for as long as the program runs. The action's own failures are its to handle.
watchRC :: Locations -> IO () -> IO ()
watchRC Locations{rc} changed = do
    Directory.createDirectoryIfMissing True (FilePath.takeDirectory rc)
    ready <- Concurrent.newEmptyMVar
    let written event =
            FSNotify.eventPath event == rc && case event of
                FSNotify.Added{} -> True
                FSNotify.Modified{} -> True
                _ -> False
    _ <- Concurrent.forkIO do
        FSNotify.withManager \manager -> do
            _ <- FSNotify.watchDir manager (FilePath.takeDirectory rc) written (const changed)
            Concurrent.putMVar ready ()
            Monad.forever (Concurrent.threadDelay 1_000_000_000)
    Concurrent.takeMVar ready

asMain :: HekhalM () -> HekhalM ()
asMain = id

-- | The RC module's @main@, an action of the shell, if the module has one: what the user binds keys with. Why it can't be had, if it can't.
rcMain :: REPL.REPL IO -> IO (Either Text (Maybe (HekhalM ())))
rcMain repl = do
    exports <- (REPL.introspection repl).exportsOf (Name (Just Modules) "RC")
    case exports of
        Right names | Name (Just Values) "main" `elem` names -> either (Left . REPLFailure.render) (Right . Just) <$> REPL.evaluate (REPL.introspection repl) [] 'asMain "RC.main"
        _ -> pure (Right Nothing)
