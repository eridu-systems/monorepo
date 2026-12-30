-- | Compiles the module of a derivation of ./default.nix.
module Main (main) where

import Control.Concurrent.MVar (readMVar)
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (traverse_)
import Data.Function ((&))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC
import GHC.Builtin.Utils (knownKeyNames)
import GHC.Driver.DynFlags (targetProfile)
import GHC.Driver.Env (hsc_dflags)
import GHC.Driver.Phases (StopPhase (NoStop))
import GHC.Driver.Pipeline (oneShot)
import GHC.Fingerprint (fingerprint0)
import GHC.Iface.Binary
import GHC.Platform.Profile (Profile (..))
import GHC.Platform.Ways (Way (WayDyn), addWay)
import GHC.Runtime.Loader (initializeSessionPlugins)
import GHC.Types.Name.Cache (NameCache (..), initNameCache)
import GHC.Unit.Module.Deps (Dependencies (..))
import GHC.Unit.Module.Env (moduleEnvKeys)
import GHC.Unit.Module.ModIface
import System.Directory
import System.Environment (getEnv)
import System.Exit (exitFailure)
import System.FilePath
import System.IO

main :: IO ()
main = do
    traverse_ (`hSetEncoding` utf8) [stdout, stderr]
    name <- getEnv "name"
    source <- getEnv "source"
    imported <- words <$> getEnv "imports"
    loaded <- pairs . words <$> getEnv "loaded"
    embedded <- pairs . words <$> getEnv "embedded"
    flags <- words <$> getEnv "flags"
    interface <- getEnv "interface"
    object <- getEnv "object"
    documented <- getEnv "documented"
    static <- getEnv "static"
    let ways = "dyn_" : ["" | static == "1"]
    let path = moduleNameSlashes (mkModuleName name)
        file = "src" </> path <.> "hs"
    source `linkedAt` file
    embedded & traverse_ \(place, contents) -> contents `linkedAt` place
    visible <- closure Map.empty (imported <> map fst loaded)
    forM_ (Map.toList visible) \(other, store) -> forM_ ways \way ->
        (store </> "module" <.> (way <> "hi")) `linkedAt` ("build" </> other <.> (way <> "hi"))
    forM_ loaded \(_, store) -> do
        other <- readFile (store </> "path")
        forM_ ways \way -> (store </> dotted other <.> (way <> "o")) `linkedAt` ("build" </> other <.> (way <> "o"))
    createDirectoryIfMissing True (takeDirectory ("build" </> path))
    compiled <- compile (flags <> ["-ibuild", "-odir", "build", "-hidir", "build"]) file
    traverse_ createDirectory [interface, object, documented]
    mentioned <-
        Set.unions <$> forM ways \way -> do
            let profile = if way == "dyn_" then compiled{profileWays = addWay WayDyn (profileWays compiled)} else compiled
                suffix = way <> "hi"
            cache <- initNameCache 'r' knownKeyNames
            whole <- withoutHistory <$> readBinIface profile cache IgnoreHiWay QuietBinIFace ("build" </> path <.> suffix)
            writeBinIface profile QuietBinIFace NormalCompression (documented </> "module" <.> suffix) whole
            writeBinIface profile QuietBinIFace NormalCompression (interface </> "module" <.> suffix) (set_mi_docs Nothing whole)
            named <- moduleEnvKeys <$> readMVar cache.nsNames
            pure (Set.fromList (map (moduleNameSlashes . moduleName) (named <> dep_orphs (mi_deps whole) <> dep_finsts (mi_deps whole))))
    forM_ [interface, object, documented] \output -> writeFile (output </> "path") path
    writeFile (interface </> "mentioned") (unlines (Map.elems (Map.restrictKeys visible mentioned)))
    forM_ ways \way -> copyFile ("build" </> path <.> (way <> "o")) (object </> name <.> (way <> "o"))
  where
    dotted = map \c -> if c == '/' then '.' else c
    pairs (a : b : rest) = (a, b) : pairs rest
    pairs _ = []

linkedAt :: FilePath -> FilePath -> IO ()
linkedAt target place = do
    createDirectoryIfMissing True (takeDirectory place)
    createFileLink target place

-- | The interfaces and those that they mention, by the path of the module.
closure :: Map FilePath FilePath -> [FilePath] -> IO (Map FilePath FilePath)
closure seen [] = pure seen
closure seen (store : rest) = do
    path <- readFile (store </> "path")
    if Map.member path seen
        then closure seen rest
        else do
            mentioned <- lines <$> readFile (store </> "mentioned")
            closure (Map.insert path store seen) (mentioned <> rest)

compile :: [String] -> FilePath -> IO Profile
compile flags file = do
    libdir <- getEnv "libdir"
    runGhc (Just libdir) do
        logger <- getLogger
        initial <- getSessionDynFlags
        (dynamic, unknown, _) <- parseDynamicFlags logger initial{ghcMode = OneShot, ghcLink = NoLink} (map noLoc flags)
        unless (null unknown) (liftIO (fail ("unknown flags: " <> unwords (map unLoc unknown))))
        handleSourceError (\failure -> printException failure >> liftIO exitFailure) do
            setSessionDynFlags dynamic
            initializeSessionPlugins
            session <- getSession
            liftIO (oneShot session NoStop [(file, Nothing)])
            pure (targetProfile (hsc_dflags session))

-- | An interface without what only GHC's own recompilation check reads, which changes with every edit.
withoutHistory :: ModIface -> ModIface
withoutHistory interface =
    interface
        & set_mi_src_hash fingerprint0
        & set_mi_usages []
        & set_mi_final_exts (mi_final_exts interface){mi_iface_hash = fingerprint0}
