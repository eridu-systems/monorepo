-- | What an installable's string completes to. These are flake references (the registry's names, and file names for a path), and after the @#@ the attributes of the flake, which @nix eval@ names, once for each locked revision.
module Replumb.Internal.Nix.Completion (installables) where

import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Replumb.BuildTime (builtIn)
import Replumb.Complete (Complete (..), Completion (..), Path (..))
import Replumb.Internal.Home (expandHome)
import System.Directory qualified as Directory
import System.Exit qualified as Exit
import System.FilePath qualified as FilePath
import System.IO.Unsafe qualified as Unsafe
import System.Info qualified as Info
import System.Process qualified as Process
import System.Timeout qualified as Timeout

-- | The completions of an installable's text: registry names and paths, and after a @#@ the flake's attributes.
installables :: String -> IO [Completion]
installables literal = case break (== '#') literal of
    (reference, '#' : prefix) -> do
        names <- attributeNames reference
        pure [Completion (reference <> "#" <> name) True Nothing Nothing | name <- names, prefix `List.isPrefixOf` name]
    (prefix, _)
        | isPath prefix -> fmap (\completion -> completion{finished = False}) <$> complete (Proxy @Path) prefix
        | otherwise -> do
            names <- registryNames
            pure [Completion (name <> "#") False Nothing Nothing | name <- names, prefix `List.isPrefixOf` name]

isPath :: String -> Bool
isPath reference = any (`List.isPrefixOf` reference) [".", "/", "~"]

nix :: [String] -> IO (Maybe ByteString.ByteString)
nix arguments = either (\(_ :: Exception.IOException) -> Nothing) Monad.join <$> Exception.try (Timeout.timeout 30_000_000 run)
  where
    run = do
        let command = (Process.proc $(builtIn "nix") (["--extra-experimental-features", "nix-command flakes"] <> arguments)){Process.std_out = Process.CreatePipe, Process.std_err = Process.NoStream, Process.close_fds = True}
        Process.withCreateProcess command \_ output _ handle -> do
            contents <- traverse ByteString.hGetContents output
            code <- Process.waitForProcess handle
            pure (if code == Exit.ExitSuccess then contents else Nothing)

registryNames :: IO [String]
registryNames = maybe [] (Set.toAscList . Set.fromList . Maybe.mapMaybe name . lines . Text.unpack . Text.Encoding.decodeUtf8) <$> nix ["registry", "list"]
  where
    name line = case words line of
        _ : flake : _ -> List.stripPrefix "flake:" flake
        _ -> Nothing

resolved :: String -> IO String
resolved reference
    | isPath reference = FilePath.dropTrailingPathSeparator <$> (expandHome reference >>= Directory.makeAbsolute)
    | otherwise = pure reference

attributeNames :: String -> IO [String]
attributeNames reference = do
    flake <- resolved reference
    nix ["flake", "metadata", "--json", flake] >>= \case
        Nothing -> pure []
        Just metadata -> case Aeson.eitherDecodeStrict metadata >>= Aeson.parseEither lockedRevision of
            Left _ -> pure []
            Right revision ->
                Map.lookup revision <$> IORef.readIORef cache >>= \case
                    Just names -> pure names
                    Nothing -> do
                        names <- evaluateNames flake
                        names <$ IORef.modifyIORef' cache (Map.insert revision names)
  where
    lockedRevision = Aeson.withObject "metadata" \metadata -> do
        locked <- metadata Aeson..: "locked"
        locked Aeson..: "narHash" :: Aeson.Parser Text

cache :: IORef.IORef (Map.Map Text [String])
cache = Unsafe.unsafePerformIO (IORef.newIORef Map.empty)
{-# NOINLINE cache #-}

evaluateNames :: String -> IO [String]
evaluateNames flake =
    nix ["eval", "--json", "--impure", "--expr", expression] <&> \case
        Just names -> maybe [] (Set.toAscList . Set.fromList) (Aeson.decodeStrict names)
        Nothing -> []
  where
    expression =
        "let flake = builtins.getFlake "
            <> literal flake
            <> "; system = "
            <> literal system
            <> "; names = output: if flake ? ${output} && flake.${output} ? ${system} then builtins.attrNames flake.${output}.${system} else [];"
            <> " in builtins.concatMap names [\"packages\" \"devShells\" \"legacyPackages\"]"
    system = Info.arch <> "-" <> Info.os
    literal text = "\"" <> concatMap escape text <> "\""
    escape = \case
        '"' -> "\\\""
        '\\' -> "\\\\"
        '$' -> "\\$"
        '\n' -> "\\n"
        character -> [character]
