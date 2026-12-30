-- | Running the @nix@ that replumb has built in.
module Replumb.Internal.Nix (nix, succeeding) where

import Control.Exception qualified as Exception
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.BuildTime (builtIn)
import Replumb.Command qualified as Command
import System.Exit qualified as Exit

-- | A subcommand and its arguments.
nix :: (MonadUnliftIO m) => Text -> [Text] -> m Command.CommandResult
nix subcommand arguments = Command.capture (Command.command $(builtIn "nix") (["--extra-experimental-features", "nix-command flakes", subcommand] <> arguments))

-- | What it wrote, or its failure thrown, said by the function of what it wrote to standard error.
succeeding :: (MonadUnliftIO m) => (Text -> Text) -> m Command.CommandResult -> m Text
succeeding failure ran =
    ran >>= \result -> case result.exitCode of
        Exit.ExitSuccess -> pure result.stdout
        Exit.ExitFailure _ -> MonadIO.liftIO (Exception.throwIO (userError (Text.unpack (failure result.stderr))))
