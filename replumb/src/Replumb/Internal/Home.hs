-- | The one place a leading @~@ becomes a home directory.
module Replumb.Internal.Home (expandHome) where

import Control.Exception qualified as Exception
import System.Directory qualified as Directory
import System.Posix.User qualified as User

-- | The path with a leading @~@ or @~/@ taken as the home directory and a leading @~user@ as that user's; a path that doesn't start so, or names no user, is as it is.
expandHome :: FilePath -> IO FilePath
expandHome path = case path of
    '~' : rest -> case break (== '/') rest of
        ("", after) -> (<> after) <$> Directory.getHomeDirectory
        (user, after) -> either (const path) ((<> after) . User.homeDirectory) <$> Exception.try @IOError (User.getUserEntryForName user)
    _ -> pure path
