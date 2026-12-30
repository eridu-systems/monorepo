-- | Requests on their way to a site, and its answers on their way back.
module Relay (plain, substituting, badGateway) where

import Control.Concurrent.Async (race_)
import Control.Exception (handle, throwIO)
import Control.Monad (forever, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (byteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.CaseInsensitive qualified as CI
import Data.Char (toLower)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Client.Internal (BodyReader, Connection (..), Manager, Response (..), dummyManaged, getResponse, requestBuilder, withConnection)
import Network.HTTP.Client.Internal qualified as Client
import Network.HTTP.Types
import Network.Wai (Application, rawPathInfo, rawQueryString, responseLBS, responseRaw, responseStream)
import Network.Wai qualified as Wai
import Network.Wai.Handler.WebSockets (getRequestHead, isWebSocketsReq, runWebSockets)
import Network.WebSockets qualified as WebSockets
import Network.WebSockets.Client (streamToClientConnection)
import Network.WebSockets.Stream (makeStream)

import Decoding
import Disguise
import Secret

-- | Through squid, as it is.
plain :: Manager -> Client.Proxy -> (ByteString, Int) -> Application
plain manager squid site request respond =
    exchange manager (outgoing request){Client.host = fst site, Client.port = snd site, Client.proxy = Just squid, Client.requestBody = streamed request} \_ response ->
        respond (answered (responseStatus response) (endToEnd (responseHeaders response)) pure response)

-- | Over TLS to the site, with the real values of the secrets that the user has at it for their fakes, and in what comes back the fakes for all real values that the user has fakes of.
-- Each request has a connection of its own, so what a site sends after an answer is part of no other.
substituting :: Manager -> ByteString -> IO [(Secret, Pair)] -> Application
substituting manager site held request respond
    | Wai.requestMethod request == "CONNECT" || any ((/= site) . withoutPort . Char8.map toLower) (named hHost) =
        respond (responseLBS (mkStatus 421 "Misdirected Request") [] "This connection is for another host.\n")
    | otherwise = do
        secrets <- held
        let spent = filter (isSpent . fst) secrets
            headers = foldl' (flip inHeaders) original spent
            fields = [(place, pair) | (secret, pair) <- spent, place <- bodyPlaces target (fromMaybe "" (lookup hContentType original)) secret]
            cover = disguise (snd <$> secrets)
        body <-
            if null fields || not (null (named hContentEncoding))
                then pure (streamed request)
                else Client.RequestBodyBS . (\sent -> foldl' (\done (place, pair) -> inBody place pair done) sent fields) . Lazy.toStrict <$> Wai.strictRequestBody request
        let sent =
                (outgoing request)
                    { Client.host = site
                    , Client.port = 443
                    , Client.secure = True
                    , Client.requestBody = body
                    , Client.requestHeaders =
                        [(name, if name == hAcceptEncoding && not (ByteString.null value) then "gzip, br" else value) | (name, value) <- without [hRange] headers]
                            <> if isWebSocket then [(hConnection, "Upgrade"), (hUpgrade, "websocket")] else [(hConnection, "close")]
                    }
        exchange manager sent \connection response -> respond (covered cover connection response)
  where
    named name = [value | (name', value) <- Wai.requestHeaders request, name' == name]
    withoutPort host = fromMaybe host (ByteString.stripSuffix ":443" host)
    target = rawPathInfo request <> rawQueryString request
    original = Client.requestHeaders (outgoing request)
    isWebSocket = isWebSocketsReq request
    -- A page of another site that has learnt a fake may not spend it from the agent's browser, which says whose the page is.
    isSpent secret = site `elem` sites && all (`elem` map ("https://" <>) sites) (named hOrigin)
      where
        sites = encodeUtf8 <$> secret.sites
    inHeaders (secret, pair) headers = [(name, if name `elem` headerPlaces secret then inHeader pair value else value) | (name, value) <- headers]
    covered cover connection response
        | code == 101 && isWebSocket && null (said hSecWebSocketExtensions) = webSocket cover connection headers request
        -- a part of the whole could end within a value, and nobody asked for one
        | code < 200 || code == 206 || not (null (said hContentRange)) = hangUp
        | said hTransferEncoding `notElem` [[], ["chunked"]] = hangUp
        | otherwise = case decoding encoding of
            Nothing -> hangUp
            Just decode -> answered status (if encoding == "identity" then headers else without [hContentEncoding, hContentLength] headers) (\sink -> covering cover sink >>= decode) response
      where
        code = statusCode (responseStatus response)
        status = mkStatus code (whole cover (statusMessage (responseStatus response)))
        headers = [(CI.map (whole cover) name, whole cover value) | (name, value) <- endToEnd (responseHeaders response)]
        said name = [Char8.map toLower (Char8.strip value) | (name', value) <- responseHeaders response, name' == name]
        encoding = if null (said hContentEncoding) then "identity" else Char8.intercalate ", " (said hContentEncoding)

-- | The request without where it goes and its body.
outgoing :: Wai.Request -> Client.Request
outgoing request =
    Client.defaultRequest
        { Client.method = Wai.requestMethod request
        , Client.path = rawPathInfo request
        , Client.queryString = rawQueryString request
        , Client.requestHeaders = headers <> [(hAcceptEncoding, "") | hAcceptEncoding `notElem` map fst headers]
        , Client.decompress = const False
        }
  where
    -- http-client takes the empty one for none, and none for gzip
    headers = without [hHost, hContentLength, hExpect, hSecWebSocketExtensions] (endToEnd (Wai.requestHeaders request))

streamed :: Wai.Request -> Client.RequestBody
streamed request = case Wai.requestBodyLength request of
    Wai.KnownLength size -> Client.RequestBodyStream (fromIntegral size) pieces
    Wai.ChunkedBody -> Client.RequestBodyStreamChunked pieces
  where
    pieces :: Client.GivesPopper ()
    pieces give = give (Wai.getRequestBodyChunk request)

-- | Unlike http-client's own, it follows nothing, tries nothing again, and leaves the connection to who asks for it to be upgraded.
exchange :: Manager -> Client.Request -> (Connection -> Response BodyReader -> IO a) -> IO a
exchange manager request use = withConnection request manager \connection -> do
    void (requestBuilder request connection)
    getResponse Nothing Nothing Nothing request (dummyManaged connection) Nothing >>= use connection

-- | The answer, with its body by way of what is made of where it goes.
answered :: Status -> ResponseHeaders -> (Sink -> IO Sink) -> Response BodyReader -> Wai.Response
answered status headers through response = responseStream status headers \write flush -> do
    sink <- through \piece -> unless (ByteString.null piece) (write (byteString piece) >> flush)
    let loop = do
            chunk <- responseBody response
            sink chunk
            unless (ByteString.null chunk) loop
    loop

covering :: Disguise -> Sink -> IO Sink
covering cover sink = do
    held <- newIORef ""
    pure \chunk -> do
        ready <- atomicModifyIORef' held \old -> let (now, later) = feed cover old chunk in (later, now)
        unless (ByteString.null ready) (sink ready)

-- | Message by message, uncompressed, as nobody was offered compression.
webSocket :: Disguise -> Connection -> ResponseHeaders -> Wai.Request -> Wai.Response
webSocket cover connection headers request = responseRaw run hangUp
  where
    run receive send = handle ended (runWebSockets options (getRequestHead request) session receive send)
    options = WebSockets.defaultConnectionOptions
    session pending = do
        program <- WebSockets.acceptRequestWith pending WebSockets.defaultAcceptRequest{WebSockets.acceptHeaders = without ["Sec-WebSocket-Accept"] headers}
        stream <- makeStream (some <$> connectionRead connection) (mapM_ (connectionWrite connection . Lazy.toStrict))
        site <- streamToClientConnection stream options
        race_ (pump program site id) (pump site program (Lazy.fromStrict . whole cover . Lazy.toStrict))
    pump from to change = forever (WebSockets.receive from >>= WebSockets.send to . inMessage change)
    some chunk = if ByteString.null chunk then Nothing else Just chunk
    ended = \case
        WebSockets.ConnectionClosed -> pure ()
        other -> throwIO other

inMessage :: (Lazy.ByteString -> Lazy.ByteString) -> WebSockets.Message -> WebSockets.Message
inMessage change = \case
    WebSockets.ControlMessage control -> WebSockets.ControlMessage case control of
        WebSockets.Close code reason -> WebSockets.Close code (change reason)
        WebSockets.Ping said -> WebSockets.Ping (change said)
        WebSockets.Pong said -> WebSockets.Pong (change said)
    WebSockets.DataMessage _ _ _ message -> WebSockets.DataMessage False False False case message of
        WebSockets.Text text _ -> WebSockets.Text (change text) Nothing
        WebSockets.Binary bytes -> WebSockets.Binary (change bytes)

-- | Without the headers that are about one connection.
endToEnd :: [Header] -> [Header]
endToEnd headers = without (hopByHop <> [hContentLength | any ((== hTransferEncoding) . fst) headers]) headers
  where
    hopByHop = [hConnection, "Keep-Alive", "Proxy-Connection", "Proxy-Authorization", hTE, hTrailer, hTransferEncoding, hUpgrade]

without :: [HeaderName] -> [Header] -> [Header]
without names = filter ((`notElem` names) . fst)

hSecWebSocketExtensions :: HeaderName
hSecWebSocketExtensions = "Sec-WebSocket-Extensions"

-- | The connection ends without an answer.
hangUp :: Wai.Response
hangUp = responseRaw (\_ _ -> pure ()) badGateway

badGateway :: Wai.Response
badGateway = responseLBS badGateway502 [(hContentType, "text/plain")] "The secrets proxy has no answer of this site that it can read, or the site's certificate is not good.\n"
