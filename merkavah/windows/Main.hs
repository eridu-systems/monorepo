-- | @merkavah-windows@: what agents see of the web and of programs with windows, each command a process of its own, which can be walled off.
module Main (main) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text.Encoding (encodeUtf8)
import Merkavah.Computer.Browser (withBrowser)
import Merkavah.Computer.Screen (withScreens)
import Merkavah.Computer.Serve (serve)
import Merkavah.DevTools (Chromium (..))
import Merkavah.Web.Chromium (Rendered (..), picture, render)
import Merkavah.Web.Reddit qualified as Reddit
import Merkavah.Web.URL (parseURL)
import Merkavah.Web.Visits (Visits, newVisits, unhurried, visit)
import Merkavah.Web.X qualified as X
import Network.HTTP.Types qualified as HTTP.Types
import Network.Socket qualified as Socket
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Options.Applicative qualified as Options
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.IO qualified as IO
import System.Posix.Signals qualified as Signals

main :: IO ()
main = Monad.join (Options.execParser (Options.info (Options.helper <*> commands) mempty))
  where
    commands =
        Options.hsubparser . mconcat $
            [ Options.command "pages" (Options.info (pages <$> chromium) (Options.progDesc "Serves pages as Chromium draws them, on the socket that systemd passes"))
            , Options.command "browser" (Options.info (browser <$> profile <*> patience <*> chromium) (Options.progDesc "Serves the windows of a Chromium, on the socket that systemd passes"))
            , Options.command "screen" (Options.info (screen <$> patience <*> Options.strArgument (Options.metavar "SOCKET")) (Options.progDesc "Serves programs with windows, on hidden screens"))
            ]
    profile = Options.strOption (Options.long "profile" <> Options.metavar "DIRECTORY" <> Options.help "where its logins are kept")
    patience = Options.option Options.auto (Options.long "patience" <> Options.metavar "SECONDS" <> Options.help "ends after so long without use")
    chromium =
        Chromium
            <$> Options.strArgument (Options.metavar "CHROMIUM" <> Options.help "its program")
            <*> Options.many (Options.strArgument (Options.metavar "ARGUMENT" <> Options.help "given to it, after a --"))

-- | Answers a URL, posted as a JSON string, with its page as Chromium draws it, or at @/picture@ with a PNG of that.
pages :: Chromium -> IO ()
pages chromium = do
    visits <- newVisits
    listener <- passed
    Warp.runSettingsSocket Warp.defaultSettings listener (drawing chromium visits)

drawing :: Chromium -> Visits -> Wai.Application
drawing chromium visits request respond =
    Wai.consumeRequestBodyStrict request >>= \body -> case Aeson.decode body >>= parseURL of
        Nothing -> respond (Wai.responseLBS HTTP.Types.status400 [] "not an http or https URL as a JSON string")
        Just url | Wai.pathInfo request == ["picture"] -> picture chromium url >>= respond . either (Wai.responseLBS HTTP.Types.status502 [] . ByteString.Lazy.fromStrict . encodeUtf8) (Wai.responseLBS HTTP.Types.status200 [(HTTP.Types.hContentType, "image/png")] . ByteString.Lazy.fromStrict)
        Just url -> drawn url >>= respond . Wai.responseLBS HTTP.Types.status200 [(HTTP.Types.hContentType, "application/json")] . Aeson.encode
  where
    drawn url
        | Just address <- Reddit.addressOf url = visit unhurried visits (\page -> page.status == 200 && Reddit.isWhole page.html) (render chromium (Just Reddit.unfolding)) address
        | X.isAddress url = visit unhurried visits ((== 200) . (.status)) (render chromium Nothing) url
        | otherwise = render chromium Nothing url

-- | An agent's own browser, until it hasn't been used for a while.
browser :: FilePath -> Double -> Chromium -> IO ()
browser profile patience chromium = do
    listener <- passed
    untilTerminated <- terminable
    withBrowser chromium profile (untilTerminated . serve patience listener)

-- | An agent's own programs with windows, until they haven't been used for a while. It says when its socket is there, or if another serves it already. @$MERKAVAH_SCREEN_TOOLS@ is where sway, grim, dbus and at-spi2-core are.
screen :: Double -> FilePath -> IO ()
screen patience path = do
    tools <- Environment.getEnv "MERKAVAH_SCREEN_TOOLS"
    served <- Exception.try @Exception.IOException (socket \client -> Socket.connect client (Socket.SockAddrUnix path))
    case served of
        Right () -> putStrLn "ready"
        Left _ -> socket \listener -> do
            Directory.removePathForcibly path
            Socket.bind listener (Socket.SockAddrUnix path)
            Socket.listen listener 16
            putStrLn "ready"
            IO.hClose IO.stdout
            untilTerminated <- terminable
            withScreens tools (untilTerminated . serve patience listener)
  where
    socket = Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close

-- | The socket that systemd passes, as its first descriptor.
passed :: IO Socket.Socket
passed = do
    listener <- Socket.mkSocket 3
    listener <$ Socket.withFdSocket listener Socket.setNonBlockIfNeeded

-- | What ends an action when the process is asked to end, so that what is around it ends in order.
terminable :: IO (IO () -> IO ())
terminable = do
    terminated <- Concurrent.newEmptyMVar
    _ <- Signals.installHandler Signals.sigTERM (Signals.Catch (Monad.void (Concurrent.tryPutMVar terminated ()))) Nothing
    pure (Async.race_ (Concurrent.takeMVar terminated))
