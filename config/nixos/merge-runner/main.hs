-- | `merge-runner`: the merge runner as ur runs it, with its ledger in @$MERKAVAH_LEDGER@, served at @$ADDRESS@.
module Main (main) where

import Control.Exception (Exception (displayException), Handler (..), IOException, catches)
import Control.Monad (void)
import Data.Text (Text)
import Data.Text qualified as Text
import Facetious (ConnectionFailure, addressFromText)
import Kushim (Ledger)
import Kushim qualified
import MergeRunner
import Merkavah.Agent (Agent (..))
import Merkavah.Moment (sleep)
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Run qualified as Run
import System.Environment (getEnv)
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcess)

main :: IO ()
main = do
    address <- getEnv "ADDRESS" >>= maybe (ioError (userError "$ADDRESS isn't HOST:PORT")) pure . addressFromText . Text.pack
    path <- ledgerPath
    let Agent start = runner address 15 environment Ears{worker, patricia}
    withOwnLedger path start

environment :: Environment
environment =
    Environment
        { repositories = "/data/git"
        , ciFile = \path -> Text.pack <$> readProcess "curl" ["--silent", "--fail", "--max-time", "30", Text.unpack ciURL <> "/" <> path] ""
        , ciURL
        , -- a file that can't be parsed stays as it is, for the deploy to judge
          format = \directory commit -> void (readCreateProcessWithExitCode (proc "format" [Text.unpack commit]){cwd = Just directory} "")
        , running = Text.strip . Text.pack <$> readProcess "/run/current-system/sw/bin/nixos-version" ["--configuration-revision"] ""
        , startDeploy = \commit -> void (readProcess "systemctl" ["start", "--no-block", unit commit] "")
        , deployment
        , startFollowing = \commit -> void (readProcess "systemctl" ["start", "--no-block", followUnit commit] "")
        , following
        , apart = 10 * 60
        }
  where
    ciURL = "https://private.git.eridu.systems/ci"

unit, followUnit :: Text -> String
unit commit = "eridu-deploy@" <> Text.unpack commit <> ".service"
followUnit commit = "eridu-follow@" <> Text.unpack commit <> ".service"

-- | A unit that failed stays so until it is started again, and one that ended well or never ran is inactive. The statuses are those of ../deploy/deploy.sh, whose last line says why.
deployment :: Text -> IO Deployment
deployment commit = do
    shown <- statusOf (unit commit)
    let failure
            | "ExecMainStatus=3" `elem` shown = WentBack
            | "ExecMainStatus=4" `elem` shown = Broken
            | otherwise = Refused
        ending
            | "ActiveState=inactive" `elem` shown = pure Ended
            | "ActiveState=failed" `elem` shown = failure <$> lastLine (unit commit)
            | otherwise = pure Deploying
    ending

-- | As a unit that never ran looks like one that ended well, its last line has to say that it did.
following :: Text -> IO Following
following commit = do
    shown <- statusOf (followUnit commit)
    said <- lastLine (followUnit commit)
    let failure
            | "ExecMainStatus=5" `elem` shown = Waits (Text.splitOn "; " said)
            | "ExecMainStatus=255" `elem` shown = Away
            | otherwise = Stayed said
        ending
            | "ActiveState=failed" `elem` shown = failure
            | "ActiveState=inactive" `notElem` shown = Following
            | (" runs " <> commit) `Text.isInfixOf` said = Followed
            | otherwise = Lost
    pure ending

statusOf :: String -> IO [String]
statusOf name = lines <$> readProcess "systemctl" ["show", "--property=ActiveState,ExecMainStatus", name] ""

lastLine :: String -> IO Text
lastLine name = Text.strip . Text.pack <$> readProcess "journalctl" ["--quiet", "--unit=" <> name, "--output=cat", "--lines=1", "_TRANSPORT=stdout"] ""

-- | While the board can't be reached, nobody has a task.
worker :: Text -> Text -> IO Bool
worker name text = reaching "board" (\shared -> tellWorker shared name text) (pure False)

-- | She restarts with some deploys.
patricia :: Text -> IO ()
patricia text = reaching "Patricia" (\ledger -> Run.tell ledger "Patricia" "the merge runner" text) (sleep 30 >> patricia text)

reaching :: forall a. Text -> (Ledger -> IO a) -> IO a -> IO a
reaching name action otherwise' =
    withOwnLedger ("@" <> Text.unpack name) action `catches` [Handler \(why :: IOException) -> failed why, Handler \(why :: ConnectionFailure) -> failed why, Handler \(why :: Kushim.LedgerError) -> failed why]
  where
    failed :: (Exception why) => why -> IO a
    failed why = hPutStrLn stderr (Text.unpack name <> ": " <> displayException why) >> otherwise'
