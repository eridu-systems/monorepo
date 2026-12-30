-- | Bytes both ways between a program and a host, which nothing looks into.
module Tunnel (withHost, splice) where

import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, bracket, finally, handle)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Streaming.Network (getSocketTCP)
import Network.HTTP.Client.Internal (Connection (..), Proxy (..), StatusHeaders (..), parseStatusHeaders, socketConnection)
import Network.HTTP.Types (Status)
import Network.Socket (ShutdownCmd (ShutdownSend), Socket, close, shutdown)
import Network.Socket.ByteString (sendAll)

-- | A connection to HOST:PORT through squid, with what squid says of it.
withHost :: Proxy -> ByteString -> (Status -> (Socket, Connection) -> IO a) -> IO a
withHost squid target use = bracket (fst <$> getSocketTCP (proxyHost squid) (proxyPort squid)) close \socket -> do
    connection <- socketConnection socket 16384
    connectionWrite connection ("CONNECT " <> target <> " HTTP/1.1\r\nHost: " <> target <> "\r\n\r\n")
    StatusHeaders status _ _ _ <- parseStatusHeaders Nothing Nothing connection Nothing mempty Nothing
    use status (socket, connection)

-- | Until the host is done. What the program has sent already goes first.
splice :: ByteString -> IO ByteString -> (ByteString -> IO ()) -> (Socket, Connection) -> IO ()
splice sent receive send (socket, connection) =
    handle (\(_ :: IOException) -> pure ()) (withAsync up \_ -> copy (connectionRead connection) send)
  where
    up = (sendAll socket sent >> copy receive (sendAll socket)) `finally` shutdown socket ShutdownSend

copy :: IO ByteString -> (ByteString -> IO ()) -> IO ()
copy from to = do
    chunk <- from
    unless (ByteString.null chunk) (to chunk >> copy from to)
