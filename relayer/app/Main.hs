-- | The @relayer@ executable: @serve@, @sign-in@ for a ChatGPT plan, and the @mcp-shim@ that a CLI calls a request's tools through.
module Main (main) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.IORef qualified as IORef
import Data.String (fromString)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Network.HTTP.Client.TLS qualified as TLS
import Network.Wai.Handler.Warp qualified as Warp
import Options.Applicative qualified as Options
import Relayer.ChatGPT.Login qualified as Login
import Relayer.Configuration (Backend (..), Configuration (..))
import Relayer.ConfigurationFile (ConfigurationFile (..))
import Relayer.Server qualified as Server
import Relayer.ToolBridge qualified as ToolBridge
import Relayer.ToolShim qualified as ToolShim
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.IO qualified as IO
import System.Posix.Signals qualified as Signals

-- | @relayer serve FILE@ runs the server, @relayer sign-in FILE@ makes the login of a ChatGPT account, @relayer mcp-shim@ the MCP server that Claude Code is given.
main :: IO ()
main = Monad.join (Options.customExecParser (Options.prefs Options.showHelpOnEmpty) (Options.info (commands Options.<**> Options.helper) mempty))

commands :: Options.Parser (IO ())
commands =
    Options.hsubparser $
        Options.command "serve" (Options.info (serve <$> argument "FILE") (Options.progDesc "Serve the Messages API as the JSON file configures it (its keys: Relayer.ConfigurationFile)"))
            <> Options.command "mcp-shim" (Options.info (ToolShim.serve <$> argument "SOCKET" <*> (Text.pack <$> argument "KEY")) (Options.progDesc "The MCP server that relayer gives the CLIs it runs"))
            <> Options.command "sign-in" (Options.info (signIn <$> argument "FILE") (Options.progDesc "Sign in to a ChatGPT plan, and keep the login in the file"))
  where
    argument = Options.strArgument . Options.metavar

signIn :: FilePath -> IO ()
signIn file = do
    manager <- TLS.newTlsManager
    Login.signIn manager Login.openAI file visit >>= either (Exit.die . ("Not signed in: " <>) . Text.unpack) (\() -> putStrLn "Signed in.")
  where
    visit address = do
        Text.IO.putStrLn ("Open this address, sign in, and allow Relayer to use your plan:\n\n" <> address <> "\n\nThe browser then ends on a page that it can't load, at http://127.0.0.1:1455/. Paste that page's whole address here:")
        Text.IO.getLine

serve :: FilePath -> IO ()
serve path = do
    file :: ConfigurationFile <- Aeson.eitherDecodeFileStrict path >>= either (\why -> Exit.die ("relayer: " <> path <> ": " <> why)) pure
    stateDirectory <- Directory.makeAbsolute file.stateDirectory
    apiKey <- ByteString.Char8.strip <$> ByteString.Char8.readFile file.keyFile
    self <- Environment.getExecutablePath
    Directory.createDirectoryIfMissing True stateDirectory
    rateLimits <- IORef.newIORef mempty
    let configuration =
            Configuration
                { stateDirectory
                , bridge = ToolBridge.socketPath stateDirectory
                , backend = ClaudeCode
                , claude = file.claude
                , agy = file.agy
                , shimCommand = [self, "mcp-shim"]
                , apiKey
                , oauthTokenFile = Nothing
                , idleGrace = file.idleGrace
                , cacheLifetime = file.cacheLifetime
                , refreshes = file.refreshes
                , toolTimeout = file.toolTimeout
                , rateLimits
                , report = IO.hPutStrLn IO.stderr . Text.unpack
                }
        settings =
            Warp.setHost (fromString file.host)
                . Warp.setPort file.port
                . Warp.setTimeout 3600
                $ Warp.defaultSettings
    mainThread <- Concurrent.myThreadId
    _ <- Signals.installHandler Signals.sigTERM (Signals.Catch (Exception.throwTo mainThread Exit.ExitSuccess)) Nothing
    Server.withApplication configuration file.accounts (\application _ -> Warp.runSettings settings application)
