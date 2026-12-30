-- | The handshake: the pqXX pattern of PQNoise (Angel, Dowling, Hülsing, Schwabe and Weber, "Post Quantum Noise"), whose KEM is X-Wing. Nothing is signed: an end proves its identity by reading what was encapsulated to its key.
--
-- > client                       server
-- >   e                     ->
-- >                         <-   ekem, s
-- >   skem, s               ->
-- >                         <-   skem
-- >   (an empty ciphertext) ->
-- >                         <-   (an empty message, or the end if it refuses)
--
-- The client learns who the server is before it says who it is itself. Only its last ciphertext proves the client's identity.
module Facetious.Internal.Handshake (
    connect,
    accept,
) where

import Control.Exception (onException, throwIO)
import Control.Monad (unless, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict (StateT (..), evalStateT, gets, modify', state)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Facetious.Internal.Connection (Connection, ConnectionFailure (..), exactly, newConnection, receive, sendAll)
import Facetious.Internal.Identity (Identity, identityOf)
import Facetious.Internal.Noise (Symmetric)
import Facetious.Internal.Noise qualified as Noise
import Facetious.Internal.XWing (KeyPair (..), PublicKey (..))
import Facetious.Internal.XWing qualified as XWing
import Network.Socket (Socket)
import Network.Socket qualified as Socket

-- | A connection over a connected socket to a server whose identity the client trusts. Throws a 'ConnectionFailure', and closes the socket, if there is to be none.
connect :: KeyPair -> (Identity -> Bool) -> Socket -> IO Connection
connect keys trusted socket =
    flip onException (Socket.close socket) $ handshake do
        ephemeral <- liftIO XWing.newKeys
        message socket [plain ephemeral.public.encoded]

        hearPlain socket XWing.ciphertextSize >>= decapsulated ephemeral >>= modify' . Noise.mixKey
        server <- hearSealed socket XWing.publicKeySize >>= publicKey
        hearEnd socket
        unless (trusted (identityOf server)) (liftIO (throwIO (UntrustedServer (identityOf server))))

        message socket [encapsulatedTo server, state (Noise.seal keys.public.encoded)]

        hearEncapsulated socket keys
        hearEnd socket

        (outgoing, incoming) <- gets Noise.split
        let (proof, next) = Noise.encrypt outgoing ByteString.empty ByteString.empty
        liftIO do
            sendAll socket proof
            connection <- newConnection socket next incoming
            receive connection >>= maybe (throwIO Refused) (const (pure connection))

-- | The client at the other end of the socket, which has proved its identity, and the connection to it. The client waits for a first, empty message, or for the end of the connection if it is refused.
accept :: KeyPair -> Socket -> IO (Identity, Connection)
accept keys socket = handshake do
    ephemeral <- hearPlain socket XWing.publicKeySize >>= publicKey
    hearEnd socket

    (ciphertext, secret) <- liftIO (XWing.encapsulate ephemeral)
    message socket [plain ciphertext <* modify' (Noise.mixKey secret), state (Noise.seal keys.public.encoded)]

    hearEncapsulated socket keys
    client <- hearSealed socket XWing.publicKeySize >>= publicKey
    hearEnd socket

    message socket [encapsulatedTo client]

    (incoming, outgoing) <- gets Noise.split
    liftIO do
        proof <- exactly socket Noise.tagSize
        (_, next) <- maybe (throwIO Forged) pure (Noise.decrypt incoming ByteString.empty proof)
        (identityOf client,) <$> newConnection socket outgoing next

type Handshake = StateT Symmetric IO

handshake :: Handshake result -> IO result
handshake steps = evalStateT steps (Noise.mixHash "facetious 1" (Noise.initial "Noise_pqXX_XWing_ChaChaPoly_SHA256"))

-- | Sends the parts and Noise's payload, which is always empty, in one write.
message :: Socket -> [Handshake ByteString] -> Handshake ()
message socket parts = do
    bytes <- sequence parts
    payload <- state (Noise.seal ByteString.empty)
    liftIO (sendAll socket (ByteString.concat bytes <> payload))

plain :: ByteString -> Handshake ByteString
plain bytes = bytes <$ modify' (Noise.mixHash bytes)

encapsulatedTo :: PublicKey -> Handshake ByteString
encapsulatedTo public = do
    (ciphertext, secret) <- liftIO (XWing.encapsulate public)
    state (Noise.seal ciphertext) <* modify' (Noise.mixKeyAndHash secret)

hearPlain :: Socket -> Int -> Handshake ByteString
hearPlain socket size = liftIO (exactly socket size) >>= plain

hearSealed :: Socket -> Int -> Handshake ByteString
hearSealed socket size = do
    sealed <- gets Noise.overhead >>= liftIO . exactly socket . (size +)
    StateT (maybe (throwIO Forged) pure . Noise.open sealed)

hearEnd :: Socket -> Handshake ()
hearEnd socket = void (hearSealed socket 0)

hearEncapsulated :: Socket -> KeyPair -> Handshake ()
hearEncapsulated socket keys = hearSealed socket XWing.ciphertextSize >>= decapsulated keys >>= modify' . Noise.mixKeyAndHash

decapsulated :: KeyPair -> ByteString -> Handshake ScrubbedBytes
decapsulated keys = maybe (liftIO (throwIO Forged)) pure . XWing.decapsulate keys

publicKey :: ByteString -> Handshake PublicKey
publicKey = maybe (liftIO (throwIO Forged)) pure . XWing.decodePublicKey
