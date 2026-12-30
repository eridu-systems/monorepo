-- | Serving: who connects, and what the service gives them.
module Facetious.Internal.Serve (
    Listener (..),
    serve,
    serveAuthorizedBy,
) where

import Control.Concurrent (forkIO, killThread, myThreadId, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (bracket, catch, finally, handle, mask, throwIO)
import Control.Monad (forever, (>=>))
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import Facetious.Internal.Connection (Connection, ConnectionFailure, close, send)
import Facetious.Internal.Handshake (accept)
import Facetious.Internal.Identity (Identity)
import Facetious.Internal.Names (readNames)
import Facetious.Internal.XWing (KeyPair)
import Foreign.C.Error (Errno (..), eCONNABORTED, eMFILE, eNFILE, eNOBUFS, eNOMEM)
import GHC.IO.Exception (IOException (ioe_errno))
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import System.Timeout (timeout)

-- | A listening socket, and the keys that the service proves its identity with.
data Listener = Listener {keys :: KeyPair, socket :: Socket}

-- | Serves each client that connects, in a thread of its own. The first function says which facet of the service an identity gets, 'Nothing' to refuse it, and the second holds the conversation, at whose end the connection is closed. The conversations end with the service.
--
-- If the machine has a file @\/etc\/facetious\/authorized@ (a line @NAME IDENTITY@ each), the identities that aren't in it are refused before the service is asked.
serve :: Listener -> (Identity -> IO (Maybe facet)) -> (facet -> Connection -> IO ()) -> IO ()
serve = serveAuthorizedBy "/etc/facetious/authorized"

serveAuthorizedBy :: FilePath -> Listener -> (Identity -> IO (Maybe facet)) -> (facet -> Connection -> IO ()) -> IO ()
serveAuthorizedBy authorized listener facetOf converse = bracket (newIORef Set.empty) (readIORef >=> traverse_ killThread) \conversations -> forever $ mask \restore -> do
    socket <- acceptNext listener.socket
    listed <- newEmptyMVar
    let ended = Socket.close socket >> myThreadId >>= \own -> atomicModifyIORef' conversations ((,()) . Set.delete own)
    thread <- forkIO ((takeMVar listed >> restore (handle (\(_ :: ConnectionFailure) -> pure ()) (conversation socket))) `finally` ended)
    atomicModifyIORef' conversations ((,()) . Set.insert thread)
    putMVar listed ()
  where
    conversation socket =
        timeout (handshakeSeconds * 1_000_000) (accept listener.keys socket) >>= traverse_ \(client, connection) -> do
            mayConnect <- maybe True (any (Set.member client)) <$> readNames authorized
            facet <- if mayConnect then facetOf client else pure Nothing
            for_ facet \given -> send connection "" >> converse given connection
            close connection

-- | How long a client has to prove its identity, so that those that don't aren't waited for forever.
handshakeSeconds :: Int
handshakeSeconds = 10

-- | Too many open files, or a client that left before it was accepted, don't end the service.
acceptNext :: Socket -> IO Socket
acceptNext listening =
    (fst <$> Socket.accept listening) `catch` \(failure :: IOException) ->
        if failure.ioe_errno `elem` [Just code | Errno code <- [eCONNABORTED, eMFILE, eNFILE, eNOBUFS, eNOMEM]]
            then threadDelay 100_000 >> acceptNext listening
            else throwIO failure
