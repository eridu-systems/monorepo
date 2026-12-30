-- | The operator's functions from haskshell that hekhal's REPL has no equivalent
-- of: programs that take the terminal, the password store, the deploy
-- commands. What replumb has already is not repeated here: @[sh|…|]@ for
-- @sh@, @find root (glob pattern)@ for @fd@, @grep@ for @rg@.
module Haskshell (
  btop,
  imv,
  less,
  mpv,
  nvim,
  tree,
  deployEridu,
  nixFlakeUpdateCeremony,
  nixosRebuildSwitch,
  reboot,
  shutdown,
  Password (..),
  passmAdd,
  passmGet,
  passmRm,
) where

import Data.Proxy (Proxy (..))
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb
import Replumb.Complete (Complete (..), Completion (..))
import System.Directory (getHomeDirectory)
import System.FilePath ((</>))

runWithGlob :: Text -> Glob -> IO ()
runWithGlob cmd glob =
    expand glob >>= \paths -> attach (command cmd (map Text.pack paths))

nvim :: Glob -> IO ()
nvim = runWithGlob "nvim"

mpv :: Glob -> IO ()
mpv = runWithGlob "mpv"

imv :: Glob -> IO ()
imv = runWithGlob "imv"

less :: Glob -> IO ()
less = runWithGlob "less"

tree :: Glob -> IO ()
tree = runWithGlob "tree"

btop :: IO ()
btop = attach (command "btop" [])

nixosRebuildSwitch :: Text -> IO ()
nixosRebuildSwitch host = switchTo host ""

deployEridu :: IO ()
deployEridu = switchTo "eridu" "--target-host @username@@eridu.systems --ask-sudo-password"

-- The flake's `ours` has the machines with their real values, which nixos-rebuild's own --flake can't name.
switchTo :: Text -> Text -> IO ()
switchTo host options =
  attach (command "bash" ["-c", "system=$(nix build --no-link --print-out-paths \".#ours.nixosConfigurations.$1.config.system.build.toplevel\") && nixos-rebuild switch --sudo --store-path \"$system\" " <> options, "bash", host])

nixFlakeUpdateCeremony :: Text -> IO ()
nixFlakeUpdateCeremony flake = do
  attach (command "nix" ["flake", "update", flake])
  attach (command "git" ["commit", "-am", "nix flake update " <> flake])
  attach (command "git" ["push"])

reboot :: IO ()
reboot = attach (command "reboot" [])

shutdown :: IO ()
shutdown = attach (command "shutdown" ["now"])

-- | An entry in the password store, named by its path within it.
newtype Password = Password String

instance IsString Password where
  fromString = Password

-- | Completes like a path within the store, leaving out passm's own files.
instance Complete Password where
  complete _ partial = do
    store <- passwordStore
    found <- complete (Proxy @Path) (store ++ "/" ++ partial)
    pure
      [ entry {completed = name}
      | entry <- found
      , let name = drop (length store + 1) (completed entry)
      , name `notElem` ["passm-ident.age", "usernames.json"]
      ]

passwordStore :: IO FilePath
passwordStore = (</> "GIT/passwords") <$> getHomeDirectory

-- passm works on the store it is run in
passm :: Text -> Password -> IO ()
passm action (Password name) = do
  store <- passwordStore
  attach (command "sh" ["-c", "cd \"$1\" && exec passm \"$2\" \"$3\"", "sh", Text.pack store, action, Text.pack name])

-- | Copies a password and shows its username.
passmGet :: Password -> IO ()
passmGet = passm "get"

-- | Asks for a username and password, generating the password if it's left
-- empty.
passmAdd :: Password -> IO ()
passmAdd = passm "add"

-- | Removes a password.
passmRm :: Password -> IO ()
passmRm = passm "rm"
