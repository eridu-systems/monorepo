{-# LANGUAGE Trustworthy #-}

-- | Modules of files, compiled into the session and imported into its scope.
module Replumb.Internal.REPL.Load (
    loadModules,
    unloadModules,
    sourceFile,
) where

import Control.Concurrent.MVar qualified as MVar
import Control.Monad qualified as Monad
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.Env qualified as GHC (hscActiveUnitId, hscInterp, hscUpdateFlags, hsc_units)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Monad qualified as GHC (modifySession)
import GHC.Linker.Loader qualified as GHC (Loader (..), getLoaderState, loadModule)
import GHC.Linker.Types qualified as GHC (LinkerEnv (..), LoadedPkgInfo (..), LoaderState (..))
import GHC.Runtime.Context qualified as GHC (InteractiveContext)
import GHC.Runtime.Interpreter.Types qualified as GHC (Interp (..))
import GHC.Types.Error qualified as GHC (MessageClass (..))
import GHC.Types.Name.Env qualified as GHC (plusNameEnv)
import GHC.Types.Unique.DFM qualified as GHC (filterUDFM, plusUDFM)
import GHC.Unit.Module.Env qualified as GHC (filterModuleEnv, plusModuleEnv)
import GHC.Unit.Module.ModSummary qualified as GHC (isBootSummary)
import GHC.Unit.State qualified as GHC (lookupUnitId)
import GHC.Unit.Types qualified as GHC (UnitId, moduleUnitId)
import GHC.Utils.Error qualified as GHC (mkLocMessage)
import GHC.Utils.Logger qualified as GHC (log_default_user_context)
import GHC.Utils.Outputable qualified as GHC (renderWithContext)
import GHC.Utils.TmpFs qualified as GHC (newTempSubDir)
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.REPL.Failure qualified as REPLFailure
import System.FilePath ((<.>), (</>))
import System.FilePath qualified as FilePath

-- | Compiles the files to optimised object code as the session's modules, so that those that import one another are found next to each other, and imports the module of each into the scope. The session's own bindings stay. A file that doesn't compile fails with GHC's messages.
loadModules :: [FilePath] -> GHC.Ghc ()
loadModules paths = do
    interactive <- GHC.hsc_IC <$> GHC.getSession
    GHC.setTargets =<< traverse (\path -> GHC.guessTarget path Nothing Nothing) paths
    withKnownPackages (optimised (List.nub (map FilePath.takeDirectory paths)) (compiled interactive))
    graph <- GHC.getModuleGraph
    let modules = [GHC.ms_mod_name summary | summary <- GHC.mgModSummaries graph, Just file <- [GHC.ml_hs_file (GHC.ms_location summary)], file `elem` paths]
    context <- GHC.getContext
    Imports.setImports (foldr (Imports.including . GHC.simpleImportDecl) context modules)

-- | Where a module that input holds is written as a file, and the files loaded before it that have a module of its name.
sourceFile :: GHC.ModuleName -> [FilePath] -> GHC.Ghc (FilePath, [FilePath])
sourceFile name loaded = do
    directory <- outputDirectory
    graph <- GHC.getModuleGraph
    pure
        ( directory </> "source" </> GHC.moduleNameSlashes name <.> "hs"
        , [file | summary <- GHC.mgModSummaries graph, GHC.ms_mod_name summary == name, Just file <- [GHC.ml_hs_file (GHC.ms_location summary)], file `elem` loaded]
        )

-- | A temporary directory of the scope's own, which the scope's flags name once it is made.
outputDirectory :: GHC.Ghc FilePath
outputDirectory = do
    environment <- GHC.getSession
    let flags = GHC.hsc_dflags environment
        make = do
            made <- MonadIO.liftIO (GHC.newTempSubDir (GHC.hsc_logger environment) (GHC.hsc_tmpfs environment) (GHC.tmpDir flags))
            made <$ GHC.modifySession (GHC.hscUpdateFlags \now -> now{GHC.objectDir = Just made})
    maybe make pure (GHC.objectDir flags)

-- | Runs the action with modules compiled to optimised object code, and found in the directories. The session has no directories at other times, or a file in one would stand for a package's module of its name.
optimised :: [FilePath] -> GHC.Ghc a -> GHC.Ghc a
optimised directories action = do
    directory <- outputDirectory
    logger <- GHC.getLogger
    original <- GHC.getSessionDynFlags
    (flags, _, _) <- GHC.parseDynamicFlags logger original (map GHC.noLoc ["-fobject-code", "-O1", "-fno-omit-yields", "-outputdir", directory])
    Catch.bracket_ (GHC.modifySession (GHC.hscUpdateFlags (const flags{GHC.importPaths = directories}))) (GHC.modifySession (GHC.hscUpdateFlags (const original))) action

-- | GHC links object code against every package that the interpreter has loaded, and fails for one that the scope doesn't see, as that of a generation loaded before.
withKnownPackages :: GHC.Ghc a -> GHC.Ghc a
withKnownPackages action = do
    environment <- GHC.getSession
    let known package = Maybe.isJust (GHC.lookupUnitId (GHC.hsc_units environment) (GHC.loaded_pkg_uid package))
        changingPackages change = MonadIO.liftIO (MVar.modifyMVar_ (GHC.loader_state (GHC.interpLoader (GHC.hscInterp environment))) (pure . fmap \state -> state{GHC.pkgs_loaded = change (GHC.pkgs_loaded state)}))
    before <- MonadIO.liftIO (GHC.getLoaderState (GHC.hscInterp environment))
    Catch.bracket_ (changingPackages (GHC.filterUDFM known)) (changingPackages (\now -> maybe now (GHC.plusUDFM now . GHC.pkgs_loaded) before)) action

-- | Takes every module that 'loadModules' compiled out of the session.
unloadModules :: GHC.Ghc ()
unloadModules =
    GHC.getTargets >>= \targets -> Monad.unless (null targets) do
        graph <- GHC.getModuleGraph
        context <- GHC.getContext
        Imports.setImports (filter (not . Imports.importsAny [Text.pack (GHC.moduleNameString (GHC.ms_mod_name summary)) | summary <- GHC.mgModSummaries graph]) context)
        interactive <- GHC.hsc_IC <$> GHC.getSession
        GHC.setTargets []
        compiled interactive

-- GHC unloads all that it interprets, of which only the unit's modules are compiled again.
keepingOthers :: GHC.UnitId -> Maybe GHC.LoaderState -> GHC.LoaderState -> GHC.LoaderState
keepingOthers unit before after = case before of
    Just earlier -> after{GHC.bcos_loaded = others GHC.bcos_loaded, GHC.objs_loaded = others GHC.objs_loaded, GHC.linker_env = (GHC.linker_env after){GHC.closure_env = GHC.plusNameEnv (GHC.closure_env (GHC.linker_env earlier)) (GHC.closure_env (GHC.linker_env after)), GHC.itbl_env = GHC.plusNameEnv (GHC.itbl_env (GHC.linker_env earlier)) (GHC.itbl_env (GHC.linker_env after))}}
      where
        others loaded = GHC.plusModuleEnv (GHC.filterModuleEnv (\module_ _ -> GHC.moduleUnitId module_ /= unit) (loaded earlier)) (loaded after)
    Nothing -> after

compiled :: GHC.InteractiveContext -> GHC.Ghc ()
compiled interactive = do
    messages <- MonadIO.liftIO (IORef.newIORef [])
    logger <- GHC.getLogger
    interpreter <- GHC.hscInterp <$> GHC.getSession
    unit <- GHC.hscActiveUnitId <$> GHC.getSession
    loader <- MonadIO.liftIO (GHC.getLoaderState interpreter)
    GHC.modifyLogger
        ( GHC.pushLogHook
            ( \previous flags class_ location doc -> case class_ of
                GHC.MCDiagnostic GHC.SevError _ _ -> IORef.modifyIORef' messages (GHC.renderWithContext (GHC.log_default_user_context flags) (GHC.mkLocMessage class_ location doc) :)
                _ -> previous flags class_ location doc
            )
        )
    result <- GHC.load GHC.LoadAllTargets `Catch.finally` GHC.modifyLogger (const logger)
    MonadIO.liftIO (MVar.modifyMVar_ (GHC.loader_state (GHC.interpLoader interpreter)) (pure . fmap (keepingOthers unit loader)))
    GHC.modifySession \environment -> environment{GHC.hsc_IC = interactive}
    case result of
        GHC.Succeeded -> do
            -- Linked now: a later load that fails overwrites the object files, and the scope goes on with these.
            environment <- GHC.getSession
            graph <- GHC.getModuleGraph
            MonadIO.liftIO (sequence_ [GHC.loadModule interpreter environment (GHC.ms_mod summary) | summary <- GHC.mgModSummaries graph, GHC.isBootSummary summary == GHC.NotBoot])
        GHC.Failed -> do
            found <- MonadIO.liftIO (IORef.readIORef messages)
            Catch.throwM (REPLFailure.BuildFailed (Text.strip (Text.pack (List.intercalate "\n" (reverse found)))))
