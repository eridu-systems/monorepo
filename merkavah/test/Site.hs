-- | Stand-in web servers.
module Site (
    withSite,
    withSocket,
    html,
    replying,
    parsed,
) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Web.URL (URL, parseURL)
import Network.HTTP.Types qualified as HTTP.Types
import Network.Socket qualified as Socket
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp

-- | Runs the action with the base URL of a server that answers each path so.
withSite :: (Text -> Wai.Response) -> (Text -> IO a) -> IO a
withSite answer action = Warp.testWithApplication (pure \request respond -> respond (answer (Text.Encoding.decodeUtf8Lenient (Wai.rawPathInfo request)))) \port -> action ("http://127.0.0.1:" <> Text.pack (show port))

-- | Runs the action with the path of a Unix socket that the application serves.
withSocket :: Wai.Application -> (FilePath -> IO a) -> IO a
withSocket application action =
    Temp.withSystemTempDirectory "site" \directory ->
        Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \listener -> do
            let path = directory </> "socket"
            Socket.bind listener (Socket.SockAddrUnix path)
            Socket.listen listener 5
            Exception.bracket (Concurrent.forkIO (Warp.runSettingsSocket Warp.defaultSettings listener application)) Concurrent.killThread (const (action path))

html :: Text -> Text -> Wai.Response
html title body = replying HTTP.Types.status200 [(HTTP.Types.hContentType, "text/html; charset=utf-8")] ("<html><head><title>" <> title <> "</title></head><body>" <> body <> "</body></html>")

replying :: HTTP.Types.Status -> HTTP.Types.ResponseHeaders -> Text -> Wai.Response
replying status headers = Wai.responseLBS status headers . ByteString.Lazy.fromStrict . Text.Encoding.encodeUtf8

parsed :: Text -> URL
parsed text = fromMaybe (error (show text)) (parseURL text)
