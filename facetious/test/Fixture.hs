-- | Keys, sockets and connected pairs for the tests.
module Fixture (
    listening,
    socketPair,
    connected,
    failure,
) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket, try)
import Facetious
import Facetious.Internal.Handshake (accept)
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream))
import Network.Socket qualified as Socket
import Test.Tasty.HUnit (assertFailure)

listening :: FilePath -> (Socket -> IO result) -> IO result
listening path = bracket (listenAt (UnixSocket path)) Socket.close

socketPair :: ((Socket, Socket) -> IO result) -> IO result
socketPair = bracket (Socket.socketPair AF_UNIX Stream Socket.defaultProtocol) \(one, other) -> Socket.close one >> Socket.close other

-- | A client's connection and its server's, which has welcomed it.
connected :: (Connection -> Connection -> IO result) -> IO result
connected use = do
    client <- newKeys
    server <- newKeys
    socketPair \(near, far) -> do
        (ours, theirs) <- concurrently (connect client (== identity server) near) do
            (_, connection) <- accept server far
            connection <$ send connection ""
        use ours theirs

-- | The failure that the action ends in.
failure :: IO result -> IO ConnectionFailure
failure action = try action >>= either pure (const (assertFailure "it didn't fail"))
