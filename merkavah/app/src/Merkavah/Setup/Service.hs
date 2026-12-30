-- | The agents as a service of the user's own systemd.
module Merkavah.Setup.Service (Confinement (..), confinement, namespacesForbidden, asksPassword, allowNamespaces, start, restart, Systemd (..), systemd, missing, active) where

import Control.Exception (IOException, bracket_, handle)
import Control.Monad (void)
import Data.Aeson (FromJSON, ToJSON)
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import GHC.Generics (Generic)
import Merkavah.Setup.Program (Directories (..))
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, doesDirectoryExist, getHomeDirectory, getXdgDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Posix.User (getEffectiveUserName)
import System.Process (CreateProcess (new_session), callProcess, proc, readCreateProcessWithExitCode, readProcessWithExitCode)

-- | Whether systemd keeps the agents from the user's files.
data Confinement
    = Confined
    | -- | It runs a unit as if it hadn't been told to.
      Ignored
    | -- | It doesn't run a unit that is told to.
      Refused
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | The user's own systemd: the machine may have none, or have one and this terminal no session of it.
data Systemd = Available | Sessionless | Absent
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

systemd :: IO Systemd
systemd = do
    answers <- succeeds "systemctl" ["--user", "show-environment"]
    booted <- doesDirectoryExist "/run/systemd/system"
    pure if answers then Available else if booted then Sessionless else Absent

-- | Whether the agents run as the service.
active :: IO Bool
active = succeeds "systemctl" ["--user", "is-active", "--quiet", "merkavah"]

-- | How to come by one, for who never used Linux.
missing :: Systemd -> Text
missing = \case
    Available -> ""
    Sessionless -> "This login has none so far. These lines, typed into a terminal, give it one and begin again:\n\n  sudo loginctl enable-linger $USER\n  export XDG_RUNTIME_DIR=/run/user/$(id -u)\n  ~/.local/bin/merkavah init"
    Absent -> "This Linux runs without it. On Windows you can turn it on: put these two lines into the file /etc/wsl.conf,\n\n  [boot]\n  systemd=true\n\nclose Ubuntu, type wsl --shutdown in PowerShell, open Ubuntu again, and type merkavah init."

-- | Tries it, with a file in the home that a confined unit can't see.
confinement :: Directories -> IO Confinement
confinement directories = do
    home <- getHomeDirectory
    let secret = home </> ".merkavah-probe"
    unitFile <- (</> "merkavah-probe.service") <$> units
    bracket_
        do
            Text.writeFile secret ""
            Text.writeFile unitFile (Text.unlines (["[Service]", "Type=oneshot", "ExecStart=/bin/sh -c " <> quoted ("! test -e '" <> Text.pack secret <> "'")] <> confining directories))
            systemctl ["daemon-reload"]
        do
            removeFile secret >> removeFile unitFile
            systemctl ["reset-failed", "merkavah-probe"]
            systemctl ["daemon-reload"]
        do
            hidden <- succeeds "systemctl" ["--user", "start", "merkavah-probe"]
            (_, status, _) <- readProcessWithExitCode "systemctl" ["--user", "show", "--property=ExecMainStatus", "--value", "merkavah-probe"] ""
            pure if hidden then Confined else if Text.strip (Text.pack status) == "1" then Ignored else Refused

-- | Whether AppArmor keeps the user's systemd from confining anything, as Ubuntu's does.
namespacesForbidden :: IO Bool
namespacesForbidden = succeeds "grep" ["-qsx", "1", "/proc/sys/kernel/apparmor_restrict_unprivileged_userns"]

-- | Whether the user's password is needed for what root alone may do.
asksPassword :: IO Bool
asksPassword = isLeft <$> sudo ["-n", "true"] ""

-- | Has AppArmor allow it, as root, by the user's password, or says why not.
allowNamespaces :: Text -> IO (Either Text ())
allowNamespaces password = sudo ["-S", "-p", "", "sh", "-c", "printf %s \"$1\" > /etc/apparmor.d/merkavah && apparmor_parser -r /etc/apparmor.d/merkavah", "sh", profile] (password <> "\n")
  where
    profile =
        "# Lets the systemd of each user confine what it runs, as its units say.\n\
        \abi <abi/4.0>,\n\
        \include <tunables/global>\n\
        \profile merkavah-user-systemd /usr/lib/systemd/systemd-executor flags=(unconfined) {\n\
        \  userns,\n\
        \}\n"

-- | In a session of its own, or it would ask on the terminal.
sudo :: [String] -> Text -> IO (Either Text ())
sudo arguments input = handle (\(why :: IOException) -> pure (Left (Text.pack (show why)))) do
    (exit, _, said) <- readCreateProcessWithExitCode (proc "env" (["LC_ALL=C", "sudo"] <> arguments)){new_session = True} (Text.unpack input)
    pure if exit == ExitSuccess then Right () else Left (if "incorrect password" `Text.isInfixOf` Text.pack said then "that isn't the password." else Text.strip (Text.pack said))

-- | Writes the unit and starts it, now and with the machine if that is allowed, which this gives.
start :: Directories -> FilePath -> Confinement -> IO Bool
start directories program confined = do
    unitFile <- (</> "merkavah.service") <$> units
    Text.writeFile unitFile $
        Text.unlines
            ( [ "# Written by `merkavah init`. `systemctl --user edit merkavah` changes it: BindPaths=/a/directory gives the agents one more."
              , "[Unit]"
              , "Description=Your agents (merkavah)"
              , "[Service]"
              , "ExecStart=" <> quoted (Text.pack program) <> " run"
              , "WorkingDirectory=" <> Text.pack directories.configuration
              , "Restart=always"
              , "RestartSec=5"
              , -- for what they commit, as they may not see the user's own configuration of git
                "Environment=GIT_AUTHOR_NAME=merkavah GIT_AUTHOR_EMAIL=merkavah@localhost GIT_COMMITTER_NAME=merkavah GIT_COMMITTER_EMAIL=merkavah@localhost"
              ]
                <> [setting | confined /= Refused, setting <- confining directories]
                <> ["[Install]", "WantedBy=default.target"]
            )
    systemctl ["daemon-reload"]
    systemctl ["enable", "merkavah"]
    restart
    -- named, as without a name it is for the session that this runs in, and `su` or a terminal of a container may have none
    user <- getEffectiveUserName
    succeeds "loginctl" ["enable-linger", user]

restart :: IO ()
restart = callProcess "systemctl" ["--user", "restart", "merkavah"]

-- | What hides everyone's files, and Windows', from the agents, and lets them write only their own. Of the user's runtime directory they'd reach systemd, and through the containers' sockets root.
confining :: Directories -> [Text]
confining Directories{configuration, private, state, cache, program} =
    [ "ProtectSystem=strict"
    , "ProtectHome=tmpfs"
    , "PrivateTmp=yes"
    , "NoNewPrivileges=yes"
    , "InaccessiblePaths=-/mnt -/media -/run/WSL -/run/docker.sock"
    , "BindPaths=" <> Text.unwords (map (quoted . Text.pack) [configuration, private, state, cache])
    , "BindReadOnlyPaths=" <> quoted (Text.pack program)
    , -- their sessions' sockets, apart from the user's. Ubuntu's systemd 259 takes a "from:to" quoted whole for one path.
      "BindPaths=" <> quoted (Text.pack sockets) <> ":" <> quoted (Text.pack (takeDirectory cache </> "replumb"))
    ]
  where
    sockets = cache </> "replumb"

-- | The directory of the user's units.
units :: IO FilePath
units = do
    directory <- getXdgDirectory XdgConfig ("systemd" </> "user")
    directory <$ createDirectoryIfMissing True directory

-- | A word of a unit's setting, as it is.
quoted :: Text -> Text
quoted text = "\"" <> Text.replace "%" "%%" (Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" text)) <> "\""

systemctl :: [String] -> IO ()
systemctl arguments = void (succeeds "systemctl" ("--user" : arguments))

succeeds :: FilePath -> [String] -> IO Bool
succeeds program arguments = handle (\(_ :: IOException) -> pure False) ((\(exit, _, _) -> exit == ExitSuccess) <$> readProcessWithExitCode program arguments "")
