-- | The proxy that agents' programs are given: what goes to a site of their user's secrets it opens ("Relay"), and all else it passes on.
module Proxy (Configuration (..), runProxy, sayKind) where

import Control.Concurrent.STM (newTVarIO)
import Control.Exception (SomeException (..), bracket, finally, handle, throwIO)
import Control.Monad (when)
import Data.Aeson (encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Default (def)
import Data.IORef (newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Typeable (cast, typeOf)
import Data.X509.CertificateStore (CertificateStore)
import Network.Connection (TLSSettings (TLSSettings))
import Network.HTTP.Client (Manager, managerSetProxy, newManager, useProxy)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (mkManagerSettings)
import Network.HTTP.Types (badRequest400, hContentType, ok200, statusCode)
import Network.Socket (SockAddr (SockAddrUnix))
import Network.Socket.BufferPool (makeRecvN)
import Network.TLS qualified as TLS
import Network.Wai
import Network.Wai.Handler.Warp
import Network.Wai.Handler.Warp.Internal qualified as Warp
import System.IO (hPutStrLn, stderr)
import System.IO.Error (ioeGetErrorType)

import Authority
import Peer
import Relay
import Secret
import ServerName
import Tunnel

data Configuration = Configuration
    { port :: Port
    , squid :: Client.Proxy
    -- ^ the only way out, which refuses the loopback and local networks
    , trusted :: CertificateStore
    -- ^ who may vouch for a site
    , authority :: Authority
    , secrets :: IO (Map Text Secret)
    , whenReady :: IO ()
    }

runProxy :: Configuration -> IO ()
runProxy configuration = do
    manager <- newManager (managerSetProxy (useProxy configuration.squid) (mkManagerSettings (TLSSettings client) Nothing))
    Warp.withII settings \internal ->
        runSettings settings (proxy configuration manager \address connection -> Warp.serveConnection connection internal Warp.emptyHandle address Warp.TCP settings)
  where
    client = (TLS.defaultParamsClient "" ""){TLS.clientShared = def{TLS.sharedCAStore = configuration.trusted}}
    settings =
        setPort configuration.port
            . setHost "127.0.0.1"
            . setTimeout 0 -- squid ends what is idle
            . setHTTP2Disabled
            . setMaxTotalHeaderLength (256 * 1024)
            . setServerName "secrets"
            . setOnException (\_ failure -> when (defaultShouldDisplayException failure) (sayKind failure))
            . setOnExceptionResponse (const badGateway)
            . setBeforeMainLoop configuration.whenReady
            $ defaultSettings

-- | All that is ever said of an exception, as its own words may have pieces of requests and answers in them.
sayKind :: SomeException -> IO ()
sayKind (SomeException failure) = hPutStrLn stderr (maybe (show (typeOf failure)) (show . ioeGetErrorType) (cast failure))

-- | Given what serves an application on a connection from an address.
proxy :: Configuration -> Manager -> (SockAddr -> Warp.Connection -> Application -> IO ()) -> Application
proxy configuration manager serve request respond = do
    user <- userOf (fromIntegral configuration.port) (remoteHost request)
    let held = maybe (pure Map.empty) (\name -> Map.mapMaybe (\secret -> (secret,) <$> pairFor name secret) <$> configuration.secrets) user
        isSite host = any (elem host . map encodeUtf8 . (.sites) . fst) <$> held
    if requestMethod request == "CONNECT"
        then case hostAndPort target of
            Just (host, 443) -> isSite host >>= \yes -> if yes then respond (raw (open host (Map.elems <$> held))) else tunnel
            _ -> tunnel
        else case hostAndPort =<< requestHeaderHost request of
            Just ("127.0.0.1", port) | port == configuration.port -> respond . responseLBS ok200 [(hContentType, "application/json")] . encode . map told . Map.toList =<< held
            Just site -> plain manager configuration.squid site request respond
            Nothing -> respond (responseLBS badRequest400 [] "For which host?\n")
  where
    target = rawPathInfo request
    told (name, (secret, pair)) = object ["name" .= name, "sites" .= secret.sites, "places" .= secret.places, "fake" .= decodeUtf8Lenient pair.fake]
    raw = (`responseRaw` badGateway)
    established = "HTTP/1.1 200 Connection established\r\n\r\n"
    tunnel = withHost configuration.squid target \status connected ->
        respond
            if statusCode status == 200
                then raw \receive send -> send established >> splice "" receive send connected
                else responseLBS status [] ""
    -- What isn't TLS to the site by its name is a tunnel after all, in which the fakes stay fakes.
    open host held receive send = do
        send established
        (name, seen) <- peekServerName receive
        if name == Just (Char8.unpack host)
            then do
                credential <- credentialFor configuration.authority (Char8.unpack host)
                withTLS credential seen receive send \connection -> serve (remoteHost request) connection (substituting manager host held)
            else withHost configuration.squid target \status connected -> when (statusCode status == 200) (splice seen receive send connected)

-- | HOST:PORT, or HOST alone, whose port is 80.
hostAndPort :: ByteString -> Maybe (ByteString, Int)
hostAndPort text = case Char8.breakEnd (== ':') text of
    (before, digits) | Just (host, _) <- Char8.unsnoc before, Just (port, "") <- Char8.readInt digits -> Just (host, port)
    _ | ByteString.null text -> Nothing
    _ -> Just (text, 80)

-- | A connection for Warp out of one that TLS begins on, of which something was read already.
withTLS :: TLS.Credential -> ByteString -> IO ByteString -> (ByteString -> IO ()) -> (Warp.Connection -> IO ()) -> IO ()
withTLS credential seen receive send use = do
    exactly <- makeRecvN seen receive
    context <-
        TLS.contextNew
            TLS.Backend{backendFlush = pure (), backendClose = pure (), backendSend = send, backendRecv = exactly}
            -- without ALPN all programs speak HTTP/1.1
            (def :: TLS.ServerParams){TLS.serverShared = def{TLS.sharedCredentials = TLS.Credentials [credential]}}
    TLS.handshake context
    bracket (newIORef =<< Warp.createWriteBuffer 16384) (\buffer -> Warp.bufFree =<< readIORef buffer) \connWriteBuffer -> do
        connHTTP2 <- newIORef False
        connAppsInProgress <- newTVarIO 0
        let connSendAll = TLS.sendData context . Lazy.fromStrict
        use
            Warp.Connection
                { connSendMany = mapM_ connSendAll
                , connSendAll
                , connSendFile = \_ _ _ _ _ -> pure ()
                , connClose = pure ()
                , -- an end within a chunked body would pass for the body's own, so it is an exception
                  connRecv =
                    handle (\(_ :: TLS.TLSException) -> pure "") (TLS.recvData context) >>= \chunk ->
                        if ByteString.null chunk then throwIO ConnectionClosedByPeer else pure chunk
                , connRecvBuf = \_ _ -> pure True
                , connWriteBuffer
                , connHTTP2
                , connMySockAddr = SockAddrUnix ""
                , connAppsInProgress
                }
            `finally` TLS.bye context
