-- | The real Claude Code, the executable of @RELAYER_CLAUDE@, behind a script that points it at a stand-in for the model's API.
module RealClaude (Setup (..), withSetup) where

import FakeAPI qualified
import Data.IORef qualified as IORef
import Data.Text qualified as Text
import Relayer.Configuration (Backend (..), Configuration (..))
import ScriptSupport (writeScript)
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp

data Setup = Setup {api :: FakeAPI.FakeAPI, configuration :: Configuration, directory :: FilePath}

withSetup :: [(String, String)] -> [FakeAPI.Reply] -> (Setup -> IO a) -> IO a
withSetup variables replies action = Temp.withSystemTempDirectory "claude-code" \directory -> FakeAPI.withFakeAPI replies \api -> do
    real <- Environment.lookupEnv "RELAYER_CLAUDE" >>= maybe (ioError (userError "RELAYER_CLAUDE is not set: the dev shell of the flake sets it to the patched Claude Code")) pure
    let exports = ["export " <> name <> "=" <> show value | (name, value) <- ("ANTHROPIC_BASE_URL", Text.unpack api.baseURL) : [("ANTHROPIC_API_KEY", "not-a-key") | "CLAUDE_CODE_OAUTH_TOKEN" `notElem` map fst variables] <> variables]
    claude <- writeScript (directory </> "claude") (unlines (exports <> ["echo started >> " <> show (directory </> "launches"), "exec " <> show real <> " \"$@\""]))
    rateLimits <- IORef.newIORef mempty
    action
        Setup
            { api
            , directory
            , configuration =
                Configuration
                    { stateDirectory = directory </> "state"
                    , bridge = directory </> "state" </> "bridge.sock"
                    , backend = ClaudeCode
                    , claude
                    , agy = "unused"
                    , shimCommand = ["unused"]
                    , apiKey = ""
                    , oauthTokenFile = Nothing
                    , idleGrace = 60
                    , cacheLifetime = 3600
                    , refreshes = 0
                    , toolTimeout = 60
                    , rateLimits
                    , report = \_ -> pure ()
                    }
            }

