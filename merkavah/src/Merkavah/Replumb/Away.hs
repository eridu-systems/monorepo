{-# LANGUAGE MultilineStrings #-}

-- | The process of an agent's sessions on another machine, over ssh. The agent has a user of its own name there, which it may log in as.
module Merkavah.Replumb.Away (Away (..), withAway) where

import Control.Exception (finally, throwIO)
import Control.Monad (filterM, forM_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facetious (userDirectory)
import System.Directory (doesFileExist, getHomeDirectory, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath (isRelative, makeRelative, takeDirectory, (</>))
import System.Posix.User (getEffectiveUserName)
import System.Process (CreateProcess (..), StdStream (CreatePipe), proc, readCreateProcessWithExitCode, withCreateProcess)

-- | The process listens at the socket, which is here. A login has this environment there.
data Away = Away {socket :: FilePath, environment :: Map String String}

-- | Runs the action while the process of this program can be reached at the socket here, which is made for that. There its socket has the other name. The process goes on there without the connection. The agent's identity goes along, whom it knows, and those of the files that there are and that lie in its home, to the same place in the one there. It throws what ssh or Nix says if that fails.
withAway :: Text -> [FilePath] -> FilePath -> FilePath -> FilePath -> (Away -> IO a) -> IO a
withAway machine files program socket name action = do
    -- not the name in $USER, which another user's shell may have left there
    user <- getEffectiveUserName
    own <- userDirectory
    key <- readFile (own </> "identity")
    known <- readFile (own </> "known")
    let host = user <> "@" <> Text.unpack machine
        ssh = ["-o", "BatchMode=yes"]
    said <- run "ssh" (ssh <> ["--", host, arriving]) (key <> "\n---\n" <> known)
    home <- getHomeDirectory
    along <- filterM (doesFileExist . (home </>)) (filter isRelative (map (makeRelative home) files))
    forM_ along \file -> readFile (home </> file) >>= run "ssh" (ssh <> ["--", host, "umask 077; mkdir -p ~/'" <> takeDirectory file <> "'; cat > ~/'" <> file <> "'"])
    _ <- run "nix" ["--extra-experimental-features", "nix-command", "copy", "--quiet", "--substitute-on-destination", "--to", "ssh://" <> host, program] ""
    let environment = Map.fromList [(variable, drop 1 value) | (variable, value) <- map (break (== '=')) (lines0 said), not (null value)]
        there = Map.findWithDefault "/" "HOME" environment </> ".cache/replumb" </> name
        serving = "setsid '" <> program <> "' '" <> there <> "' < /dev/null >> '" <> there <> ".log' 2>&1 & exec cat > /dev/null"
        tunnel = (proc "ssh" (ssh <> ["-o", "ExitOnForwardFailure=yes", "-o", "ServerAliveInterval=15", "-L", socket <> ":" <> there, "--", host, serving])){std_in = CreatePipe}
    removePathForcibly socket
    withCreateProcess tunnel (\_ _ _ _ -> action Away{socket, environment}) `finally` removePathForcibly socket
  where
    run command arguments input =
        readCreateProcessWithExitCode (proc command arguments) input >>= \case
            (ExitSuccess, out, _) -> pure out
            (ExitFailure _, _, why) -> throwIO (userError (Text.unpack (Text.strip (Text.pack why))))
    lines0 text = case break (== '\0') text of
        (one, _ : rest) -> one : lines0 rest
        (one, []) -> [one | not (null one)]

arriving :: String
arriving =
    """
    set -e
    umask 077
    mkdir -p ~/.local/share/facetious ~/.cache/replumb
    cd ~/.local/share/facetious
    given=$(cat)
    rm -f identity known
    printf '%s\n' "${given%%---*}" > identity
    printf '%s\n' "${given#*---}" > known
    env -0
    """
