-- | `eridu-tasks`: has the tasks on the message board done, each by the command `worker` (./default.nix).
module Main (main) where

import Announcing (announce)
import Control.Monad (void)
import Data.Maybe (listToMaybe)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, getCurrentTime)
import GHC.Conc (getNumProcessors)
import Kushim (Mark (..))
import Kushim qualified
import Merkavah.Event (told, woken)
import Merkavah.Fork (nameOf)
import Merkavah.Moment (now)
import Merkavah.Run (withOwnLedger)
import Silence (silence)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (callProcess, readProcess, readProcessWithExitCode)
import Tasks (Task (..))
import Tasks.Files (carry, kept, whole)
import Tasks.Running
import Usage (accountsFor, placesFor)
import Worker (Outcome (..))

main :: IO ()
main = do
    home <- getEnv "WORKERS"
    relayer <- Text.pack <$> getEnv "RELAYER"
    key <- getEnv "RELAYER_KEY"
    webhook <- getEnv "DISCORD_WEBHOOK"
    withOwnLedger "@board" \shared -> do
        let ledgerOf it = home </> Text.unpack (name it) </> "ledger.db"
            tell it text = do
                createDirectoryIfMissing True (takeDirectory (ledgerOf it))
                withOwnLedger (ledgerOf it) \ledger -> do
                    carry shared ledger text
                    at <- now
                    -- not Run.tell, which throws if a ref in it is nowhere, and would end this for all tasks
                    event <- told (if Text.null it.by then "whoever wrote the task" else it.by) at <$> whole ledger text
                    void (Kushim.transact ledger (Kushim.extend (Mark (name it)) event >>= Kushim.extend (Mark (name it)) . woken))
            run it =
                readProcessWithExitCode "worker" [Text.unpack (name it)] "" >>= \case
                    (ExitSuccess, "", _) -> ioError (userError (Text.unpack (name it) <> " was stopped"))
                    (ExitSuccess, said, _) -> Said <$> onBoard it said
                    (ExitFailure 3, asked, _) -> Asked <$> onBoard it asked
                    (ExitFailure code, _, why) -> ioError (userError (Text.unpack (name it) <> " ended with " <> show code <> ": " <> why))
            -- what the worker said, once its files are there
            onBoard it said = withOwnLedger (ledgerOf it) \ledger -> do
                text <- kept ledger (Text.strip (Text.pack said)) >>= whole ledger
                text <$ carry ledger shared text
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
        running 60 Workers{tell, run, end, silent, post = announce shared webhook . name} places shared
  where
    name it = nameOf it.ref

-- | How long a worker does nothing before whoever wrote its task is told. A long build is silent too.
silentAfter :: NominalDiffTime
silentAfter = 60 * 60
