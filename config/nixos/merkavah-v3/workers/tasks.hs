-- | `eridu-tasks`: has the tasks on the message board done, each by the command `worker` (./default.nix).
module Main (main) where

import Announcing (announce)
import Data.Maybe (listToMaybe)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, getCurrentTime)
import GHC.Conc (getNumProcessors)
import Kushim (Mark (..))
import Kushim qualified
import Merkavah.Fork (nameOf)
import Merkavah.Run (withOwnLedger)
import Merkavah.Run qualified as Run
import Silence (silence)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (callProcess, readProcess, readProcessWithExitCode)
import Tasks (Task (..))
import Tasks.Running
import Usage (accountsFor, placesFor)
import Worker (Outcome (..))

main :: IO ()
main = do
    home <- getEnv "WORKERS"
    relayer <- Text.pack <$> getEnv "RELAYER"
    key <- getEnv "RELAYER_KEY"
    webhook <- getEnv "DISCORD_WEBHOOK"
    let ledgerOf it = home </> Text.unpack (name it) </> "ledger.db"
        tell it text = do
            createDirectoryIfMissing True (takeDirectory (ledgerOf it))
            withOwnLedger (ledgerOf it) \ledger -> Run.tell ledger (Mark (name it)) (if Text.null it.by then "whoever wrote the task" else it.by) text
        run it =
            readProcessWithExitCode "worker" [Text.unpack (name it)] "" >>= \case
                (ExitSuccess, "", _) -> ioError (userError (Text.unpack (name it) <> " was stopped"))
                (ExitSuccess, said, _) -> pure (Said (Text.strip (Text.pack said)))
                (ExitFailure 3, asked, _) -> pure (Asked (Text.strip (Text.pack asked)))
                (ExitFailure code, _, why) -> ioError (userError (Text.unpack (name it) <> " ended with " <> show code <> ": " <> why))
        end it = callProcess "systemctl" ["--user", "stop", "worker-" <> Text.unpack (name it) <> "-*"]
        places = do
            time <- getCurrentTime
            -- in KiB; a worker with what it builds takes some 2 GB, and more of them on a machine that is behind already finish nothing sooner
            free <- read <$> readProcess "free-build-memory" [] "" :: IO Int
            load <- maybe 0 read . listToMaybe . drop 1 . words <$> readFile "/proc/loadavg" :: IO Double
            processors <- getNumProcessors
            if free < 3_000_000 || load > fromIntegral processors then pure 0 else placesFor time <$> accountsFor relayer key "claude-opus-5-6"
        silent it = do
            time <- getCurrentTime
            withOwnLedger (ledgerOf it) \ledger -> Kushim.transact ledger (silence silentAfter time)
    withOwnLedger "@board" (running 60 Workers{tell, run, end, silent, post = announce webhook . name} places)
  where
    name it = nameOf it.ref

-- | How long a worker does nothing before whoever wrote its task is told. A long build is silent too.
silentAfter :: NominalDiffTime
silentAfter = 60 * 60
