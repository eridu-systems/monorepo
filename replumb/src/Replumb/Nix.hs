{-# LANGUAGE Trustworthy #-}

-- | What Nix has: programs for the commands of one action, @withNix ["nixpkgs#hello"] [sh|hello|]@, and Python's libraries for the session's, @usePython ["numpy"]@.
module Replumb.Nix (
    Installable (..),
    withNix,
    withNixDevelop,
    enterNix,
    enterNixDevelop,
    usePython,
) where

import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.IO.Unlift qualified as MonadUnliftIO
import Crypto.Hash qualified as Hash
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.String (IsString)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Replumb.Complete (Complete (..))
import Replumb.Internal.Nix (nix, succeeding)
import Replumb.Internal.Nix.Completion qualified as Completion
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.Session qualified as Session
import Replumb.Message qualified as Message
import Replumb.REPL (Introspection (..))
import Replumb.REPL.Failure (REPLFailure)
import Replumb.Scope qualified as Scope
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.FilePath qualified as FilePath

-- | A flake reference of something that @nix build@ builds, or whose dev shell is taken.
newtype Installable = Installable Text.Text
    deriving (IsString)

instance Complete Installable where
    complete _ = Completion.installables

-- | Runs the action with the installables' @bin@ directories before the commands' @PATH@. A Python package brings its interpreter, which can import it: @withNix ["nixpkgs#python3Packages.requests"] [sh|python3 -c 'import requests'|]@. Threads started inside don't have them.
withNix :: (MonadUnliftIO m) => [Installable] -> m a -> m a
withNix installables action = build installables >>= within action

-- | Runs the action in the environment of the flake's dev shell.
withNixDevelop :: (MonadUnliftIO m) => Installable -> m a -> m a
withNixDevelop installable action = developmentShell installable >>= within action

-- | Makes the installables' @bin@ directories the session's, in a scope that @exit@ leaves.
enterNix :: (MonadUnliftIO m) => [Installable] -> m ()
enterNix installables = build installables >>= Scope.enter

-- | Makes the dev shell's environment the session's, in a scope that @exit@ leaves.
enterNixDevelop :: (MonadUnliftIO m) => Installable -> m ()
enterNixDevelop installable = developmentShell installable >>= Scope.enter

within :: (MonadUnliftIO m) => m a -> Session.Layer -> m a
within action layer = MonadUnliftIO.withRunInIO \run -> Session.withScopedLayer layer (run action)

-- | Has a @python3@ with these packages of nixpkgs, and with those of the calls before, on the @PATH@ of the session's commands. A restart has it there again.
usePython :: (MonadIO m) => [Text.Text] -> m ()
usePython names = MonadIO.liftIO do
    layer <- Session.sessionLayer
    let used = List.nub (maybe [] words (Map.lookup usedPython layer.environment) <> map Text.unpack names)
    directory <- python used
    Session.replaceSessionLayer (Session.Layer{directories = [directory </> "bin"], environment = Map.singleton usedPython (unwords used)} <> layer)
    asked (.repeated)

-- | The variable of the session's layer that has the packages, so that whoever makes the session again from its layer has them.
usedPython :: String
usedPython = "REPLUMB_USES_PYTHON"

-- | Builds a Python that has the packages, and gives its directory, which a link keeps from garbage collection.
python :: [String] -> IO FilePath
python names = do
    links <- Directory.getXdgDirectory Directory.XdgState ("replumb" </> "python")
    Directory.createDirectoryIfMissing True links
    let link = links </> show (Hash.hashWith Hash.SHA256 (Text.Encoding.encodeUtf8 (Text.pack (unwords names))))
    Text.unpack . Text.strip <$> succeeding (Message.nixBuildFailed . withoutTrace) (nix "build" ["--print-out-paths", "--out-link", Text.pack link, "--impure", "--expr", expression, "--argstr", "names", Text.pack (unwords names)])
  where
    expression = "{ names }: let pkgs = (builtins.getFlake \"nixpkgs\").legacyPackages.${builtins.currentSystem}; in pkgs.python3.withPackages (packages: map (name: packages.${name} or (throw \"nixpkgs has no Python package named ${name}\")) (pkgs.lib.splitString \" \" names))"

-- What Nix says of an expression that fails, without how it got there.
withoutTrace :: Text.Text -> Text.Text
withoutTrace stderr = case dropWhile (not . ("error: " `Text.isPrefixOf`)) (drop 1 trace) of
    [] -> stderr
    found -> Text.unlines found
  where
    trace = dropWhile (/= "error:") (Text.strip <$> Text.lines stderr)

asked :: (Introspection -> IO (Either REPLFailure ())) -> IO ()
asked question = Bridge.introduced >>= question >>= either Exception.throwIO pure

build :: (MonadUnliftIO m) => [Installable] -> m Session.Layer
build installables = do
    outputs <- succeeding Message.nixBuildFailed (nix "build" (["--no-link", "--print-out-paths"] <> [name | Installable name <- installables]))
    MonadIO.liftIO (withPython (Text.unpack <$> Text.lines outputs))

-- | The outputs' layer. A Python package's modules are on @PYTHONPATH@ with those of the packages it needs, which nixpkgs lists in its @nix-support@ with the interpreter.
withPython :: [FilePath] -> IO Session.Layer
withPython outputs = do
    packages <- Monad.filterM (fmap (not . null) . sitePackages) outputs
    needed <- propagated [] packages
    modules <- concat <$> traverse sitePackages needed
    interpreters <- Monad.filterM isInterpreter needed
    before <- Map.lookup "PYTHONPATH" <$> ((<>) . (.environment) <$> Session.currentLayer <*> Session.variables)
    pure
        Session.Layer
            { directories = (</> "bin") <$> List.nub (outputs <> interpreters)
            , environment = Map.fromList [("PYTHONPATH", List.intercalate ":" (modules <> filter (not . null) (Maybe.maybeToList before))) | not (null modules)]
            }

-- | The packages and what they propagate, each once, after those seen.
propagated :: [FilePath] -> [FilePath] -> IO [FilePath]
propagated seen = \case
    [] -> pure (reverse seen)
    package : rest
        | package `elem` seen -> propagated seen rest
        | otherwise -> do
            let list = package </> "nix-support" </> "propagated-build-inputs"
            present <- Directory.doesFileExist list
            inputs <- if present then words <$> readFile list else pure []
            propagated (package : seen) (rest <> inputs)

isInterpreter :: FilePath -> IO Bool
isInterpreter package = Directory.doesFileExist (package </> "bin" </> "python3")

-- | Where a package keeps its Python modules: nowhere for an interpreter, which finds its own.
sitePackages :: FilePath -> IO [FilePath]
sitePackages package = do
    interpreter <- isInterpreter package
    present <- Directory.doesDirectoryExist (package </> "lib")
    versions <- if present && not interpreter then filter ("python3" `List.isPrefixOf`) <$> Directory.listDirectory (package </> "lib") else pure []
    Monad.filterM Directory.doesDirectoryExist [package </> "lib" </> version </> "site-packages" | version <- versions]

developmentShell :: (MonadUnliftIO m) => Installable -> m Session.Layer
developmentShell (Installable name) = do
    description <- succeeding Message.nixDevelopFailed (nix "print-dev-env" ["--json", name])
    either (MonadIO.liftIO . Exception.throwIO . userError) pure (Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 description) >>= Aeson.parseEither layerOf)
  where
    layerOf = Aeson.withObject "print-dev-env" \description -> do
        variables <- description Aeson..: "variables"
        exported <- Map.mapMaybe id <$> traverse exportedValue variables
        pure
            Session.Layer
                { directories = maybe [] FilePath.splitSearchPath (Map.lookup "PATH" exported)
                , environment = exported `Map.withoutKeys` neverTaken
                }
    exportedValue = Aeson.withObject "variable" \variable -> do
        kind <- variable Aeson..: "type"
        if kind == ("exported" :: Text.Text) then Just <$> variable Aeson..: "value" else pure Nothing

neverTaken :: Set.Set String
neverTaken = Set.fromList ["PATH", "HOME", "OLDPWD", "TERM", "TZ", "SHELL", "TMP", "TMPDIR", "TEMP", "TEMPDIR", "NIX_BUILD_TOP", "NIX_LOG_FD"]
