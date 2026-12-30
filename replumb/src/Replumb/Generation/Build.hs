{-# LANGUAGE Trustworthy #-}

-- | The built-in builder: one RC file, compiled by the host's own GHC against the host's own package set into the package database of a generation. The configuration's pure values are evaluated once and written as JSON. It needs no Nix, and keeps nothing: the caller says which directory the generation is made in, as a Nix derivation does with its output directory.
module Replumb.Generation.Build (build, indexSearch, check) where

import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.Trans.Except qualified as Except
import Crypto.Hash qualified as Hash
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.IO qualified as Text.IO
import Data.Time.Clock qualified as Clock
import GHC.Paths qualified
import GHC.Settings.Config qualified as GHC (cProjectVersion)
import Replumb.Code qualified as Code
import Replumb.Generation (Generation (..))
import Replumb.Generation qualified as Generation
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.Session qualified as Session
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure (REPLFailure (..))
import System.Directory qualified as Directory
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.Posix.Temp qualified as Posix.Temp
import System.Process qualified as Process

-- | Builds the generation of the RC file's source in the directory, which is made if it isn't there and holds nothing. The source's module is named after 'Generation.moduleName'; the other modules, by name, are compiled with it into the generation's package and may be imported by it, and by each other. The expression, in scope of that module and of the modules imported, is the configuration as JSON text. A build that fails leaves what it made, which is the caller's to remove.
build :: REPL.Configuration host -> FilePath -> Text -> Map Text Text -> [Text] -> Text -> IO (Either REPLFailure Generation)
build configuration directory source modules imports expression = Except.runExceptT do
    let generation = Generation directory
    MonadIO.liftIO (Directory.createDirectoryIfMissing True directory)
    assemble configuration generation (unitName source modules imports expression configuration) source modules imports expression
    pure generation

assemble :: REPL.Configuration host -> Generation -> String -> Text -> Map Text Text -> [Text] -> Text -> Except.ExceptT REPLFailure IO ()
assemble configuration generation name source modules imports expression = do
    timed "compile and package" (compile configuration generation name source modules)
    json <- timed "load and evaluate" $ evaluateConfiguration configuration generation imports expression
    MonadIO.liftIO (Text.IO.writeFile (Generation.configurationFile generation) json)

-- A hash of the inputs, so that no two generations a process loads share a unit id: GHC's linker takes the same unit id
-- for the same library.
unitName :: Text -> Map Text Text -> [Text] -> Text -> REPL.Configuration host -> String
unitName source modules imports expression configuration =
    hashOf (Text.pack GHC.Paths.libdir : source : expression : concat [[moduleName, moduleSource] | (moduleName, moduleSource) <- Map.toList modules] <> imports <> REPL.ghcFlags configuration)

hashOf :: [Text] -> String
hashOf = take 32 . show . Hash.hashWith Hash.SHA256 . Text.Encoding.encodeUtf8 . Text.intercalate "\0"

evaluateConfiguration :: REPL.Configuration host -> Generation -> [Text] -> Text -> Except.ExceptT REPLFailure IO Text
evaluateConfiguration configuration generation imports expression = do
    repl <- MonadIO.liftIO (REPL.newREPL configuration)
    Except.ExceptT (REPL.loadGeneration repl generation)
    Except.ExceptT (REPL.evaluate (REPL.introspection repl) imports 'Bridge.asText (Code.plain expression))

compile :: REPL.Configuration host -> Generation -> String -> Text -> Map Text Text -> Except.ExceptT REPLFailure IO ()
compile configuration generation name source modules = do
    let unit = "rc-" <> name
        sourceFile = Generation.sourceFile generation
        sources = generation.directory </> "source"
        moduleNames = Generation.moduleName : Map.keys modules
        moduleFile moduleName suffix = Text.unpack (Text.replace "." "/" moduleName) <> "." <> suffix
        compilerArguments = compilerArgumentsFor configuration
    MonadIO.liftIO do
        mapM_ (Directory.createDirectoryIfMissing True . (generation.directory </>)) ["source", "interfaces", "objects", "library", "package-db"]
        Text.IO.writeFile sourceFile source
        Monad.forM_ (Map.toList modules) \(moduleName, moduleSource) -> do
            Directory.createDirectoryIfMissing True (FilePath.takeDirectory (sources </> moduleFile moduleName "hs"))
            Text.IO.writeFile (sources </> moduleFile moduleName "hs") moduleSource
    availableUnits <- MonadIO.liftIO (Async.async (Except.runExceptT unitIdentifiers))
    _ <-
        timed "compile" $
            run GHC.Paths.ghc $
                compilerArguments
                    <> ["--make", "-no-link", "-hisuf", "dyn_hi", "-osuf", "dyn_o", "-O0", "-haddock", "-this-unit-id", unit, "-i" <> sources, "-hidir", generation.directory </> "interfaces", "-odir", generation.directory </> "objects"]
                    <> [sources </> moduleFile moduleName "hs" | moduleName <- moduleNames]
    shown <- timed "show-iface" $ traverse (\moduleName -> run GHC.Paths.ghc ["-B" <> GHC.Paths.libdir, "--show-iface", generation.directory </> "interfaces" </> moduleFile moduleName "dyn_hi"]) moduleNames
    available <- timed "unit identifiers (waiting)" (Except.except =<< MonadIO.liftIO (Async.wait availableUnits))
    let dependencies = [Map.findWithDefault name' name' available | name' <- List.nub (concatMap packageDependencies shown)]
    _ <- timed "link" $ run GHC.Paths.ghc (["-B" <> GHC.Paths.libdir, "-dynamic", "-shared", "-hide-all-packages", "-o", generation.directory </> "library" </> libraryName unit] <> concat [["-package-id", Text.unpack dependency] | dependency <- dependencies] <> [generation.directory </> "objects" </> moduleFile moduleName "dyn_o" | moduleName <- moduleNames])
    MonadIO.liftIO . Text.IO.writeFile (Generation.packageDatabase generation </> unit <> ".conf") . Text.unlines $
        [ "name: rc"
        , "version: 0"
        , "id: " <> Text.pack unit
        , "key: " <> Text.pack unit
        , "exposed: True"
        , "exposed-modules: " <> Text.unwords moduleNames
        , "import-dirs: ${pkgroot}/interfaces"
        , "library-dirs: ${pkgroot}/library"
        , "dynamic-library-dirs: ${pkgroot}/library"
        , "hs-libraries: HS" <> Text.pack unit
        , "depends: " <> Text.unwords dependencies
        ]
    Monad.void (timed "recache" $ run GHC.Paths.ghc_pkg ["--package-db", Generation.packageDatabase generation, "recache"])

-- The file name that GHC looks for a unit's shared library under.
libraryName :: String -> FilePath
libraryName unit = "libHS" <> unit <> "-ghc" <> GHC.cProjectVersion <> ".so"

compilerArgumentsFor :: REPL.Configuration host -> [String]
compilerArgumentsFor configuration = ["-B" <> GHC.Paths.libdir, "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-fhide-source-paths"] <> map Text.unpack (REPL.ghcFlags configuration)

-- | Writes the generation's search index (`Generation.searchIndexFile`), which takes seconds and a lot of memory, so that `hoogle` of a host that loads the generation reads the file for each search and never the interfaces of every module on the REPL's thread. A host that rebuilds as its user edits skips it: the first `hoogle` of a session that loaded a generation with no index reads the interfaces then.
indexSearch :: REPL.Configuration host -> Generation -> IO (Either REPLFailure ())
indexSearch configuration generation = Except.runExceptT do
    repl <- MonadIO.liftIO (REPL.newREPL configuration)
    Except.ExceptT (REPL.loadGeneration repl generation)
    timed "search index" (Except.ExceptT (REPL.saveSearchIndex repl (Generation.searchIndexFile generation)))

-- | Compiles the module, a file of its name's path, without making code, to see whether it is accepted as it is under the host's flags: what it imports is checked, a module's own imports of other modules of the host aren't there to find.
check :: REPL.Configuration host -> Text -> Text -> IO (Either REPLFailure ())
check configuration name source = Exception.bracket (Directory.getTemporaryDirectory >>= \temporary -> Posix.Temp.mkdtemp (temporary </> "replumb-check")) Directory.removePathForcibly \directory -> do
    let file = directory </> Text.unpack (Text.replace "." "/" name) <> ".hs"
    Directory.createDirectoryIfMissing True (FilePath.takeDirectory file)
    Text.IO.writeFile file source
    Except.runExceptT (Monad.void (run GHC.Paths.ghc (compilerArgumentsFor configuration <> ["-fno-code", "-i" <> directory, file])))

run :: FilePath -> [String] -> Except.ExceptT REPLFailure IO Text
run program arguments = do
    (code, out, err) <- MonadIO.liftIO (Process.readCreateProcessWithExitCode (Process.proc program arguments){Process.close_fds = True} "")
    case code of
        Exit.ExitSuccess -> pure (Text.pack out)
        Exit.ExitFailure _ -> Except.throwE (BuildFailed (Text.strip (Text.pack (out <> err))))

packageDependencies :: Text -> [Text]
packageDependencies shown = concat [drop 3 (Text.words line) | line <- Text.lines shown, "direct package dependencies:" `Text.isPrefixOf` line]

unitIdentifiers :: Except.ExceptT REPLFailure IO (Map Text Text)
unitIdentifiers = Map.fromList . Maybe.mapMaybe unitOf . Text.splitOn "\n---\n" <$> run GHC.Paths.ghc_pkg ["dump"]
  where
    unitOf unit = do
        identifier <- field "id:" unit
        name <- field "name:" unit
        version <- field "version:" unit
        pure (name <> "-" <> version, identifier)
    field key unit = fmap Text.strip (Text.stripPrefix key =<< List.find (key `Text.isPrefixOf`) (Text.lines unit))

timed :: String -> Except.ExceptT REPLFailure IO a -> Except.ExceptT REPLFailure IO a
timed phase action = do
    start <- MonadIO.liftIO Clock.getCurrentTime
    result <- action
    MonadIO.liftIO do
        end <- Clock.getCurrentTime
        Session.emit Session.Error (ByteString.Char8.pack ("replumb build: " <> phase <> " took " <> show (Clock.diffUTCTime end start) <> "\n"))
    pure result
