-- | Encrypted messages over a socket, once the handshake has agreed on the keys.
--
-- A message is one or more frames, and a frame is the length of its ciphertext in two bytes, then the ciphertext, whose plaintext starts with the frame's 'Part'.
module Facetious.Internal.Connection (
    Connection,
    ConnectionFailure (..),
    newConnection,
    send,
    receive,
    close,
    exactly,
    sendAll,
) where

import Control.Concurrent.MVar (MVar, modifyMVarMasked, newMVar, putMVar, takeMVar)
import Control.Exception (Exception (..), finally, handleJust, mask, onException, throwIO)
import Control.Monad (guard, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Facetious.Internal.Identity (Identity)
import Facetious.Internal.Noise (Cipher)
import Facetious.Internal.Noise qualified as Noise
import GHC.IO.Exception (IOErrorType (ResourceVanished), IOException (ioe_type))
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket

data Connection = Connection
    { socket :: Socket
    , sending :: MVar (Maybe Cipher)
    -- ^ Nothing once a send was interrupted or the connection is closed
    , receiving :: MVar Receiving
    }

data Receiving = Receiving
    { cipher :: Cipher
    , unread :: ByteString
    , parts :: [ByteString]
    -- ^ of the message being received, newest first
    , finished :: Bool
    }

-- | Why there is no connection, or no longer one.
data ConnectionFailure
    = -- | No server is known by the name, or not where it listens.
      UnknownServer Text
    | -- | The server isn't one that the client trusts.
      UntrustedServer Identity
    | -- | The server won't have this client.
      Refused
    | -- | The other end doesn't hold the key it claims, doesn't speak facetious, or what it sent was changed on the way.
      Forged
    | -- | The connection was cut, not closed.
      Cut
    deriving stock (Eq, Show)

instance Exception ConnectionFailure where
    displayException = \case
        UnknownServer name -> "no server called " <> Text.unpack name <> " is known"
        UntrustedServer identity -> "the server is " <> show identity <> ", which isn't trusted"
        Refused -> "the server refused this identity"
        Forged -> "the other end isn't who it claims to be, or the connection was tampered with"
        Cut -> "the connection was cut"

data Part = More | Last | Close
    deriving stock (Eq, Enum, Bounded)

newConnection :: Socket -> Cipher -> Cipher -> IO Connection
newConnection socket outgoing incoming = Connection socket <$> newMVar (Just outgoing) <*> newMVar Receiving{cipher = incoming, unread = ByteString.empty, parts = [], finished = False}

-- | Sends a message of any length. Threads may send at once. An interrupted send cuts the connection.
send :: Connection -> ByteString -> IO ()
send connection message = sendFrames connection \cipher -> Just <$> frames cipher message

frames :: Cipher -> ByteString -> ([ByteString], Cipher)
frames cipher message
    | ByteString.null rest = frame cipher Last chunk
    | otherwise =
        let (first, next) = frame cipher More chunk
            (others, end) = frames next rest
         in (first <> others, end)
  where
    (chunk, rest) = ByteString.splitAt (65535 - Noise.tagSize - 1) message

frame :: Cipher -> Part -> ByteString -> ([ByteString], Cipher)
frame cipher part chunk = ([ByteString.pack [fromIntegral (size `div` 256), fromIntegral size], sealed], next)
  where
    (sealed, next) = Noise.encrypt cipher ByteString.empty (ByteString.cons (fromIntegral (fromEnum part)) chunk)
    size = ByteString.length sealed

-- | A cipher whose frames may have been sent is never used again: the state after an exception is that there is none.
sendFrames :: Connection -> (Cipher -> ([ByteString], Maybe Cipher)) -> IO ()
sendFrames connection framed = mask \restore ->
    takeMVar connection.sending >>= \case
        Nothing -> putMVar connection.sending Nothing >> throwIO Cut
        Just cipher -> do
            let (bytes, next) = framed cipher
            restore (cutWhenGone (Socket.sendMany connection.socket bytes)) `onException` putMVar connection.sending Nothing
            putMVar connection.sending next

-- | The next message, or 'Nothing' once the other end has closed the connection. It can be interrupted, and called again; masked, it is interrupted only while it waits, and no message is lost.
receive :: Connection -> IO (Maybe ByteString)
receive connection = modifyMVarMasked connection.receiving advance >>= maybe (receive connection) pure
  where
    advance state
        | state.finished = pure (state, Just Nothing)
        | ByteString.length state.unread >= 2 && ByteString.length afterSize >= size = do
            (plaintext, cipher) <- maybe (throwIO Forged) pure (Noise.decrypt state.cipher ByteString.empty sealed)
            (part, chunk) <- maybe (throwIO Forged) pure (ByteString.uncons plaintext >>= \(byte, chunk) -> (,chunk) <$> partOf byte)
            let after = state{cipher, unread}
            pure case part of
                More -> (after{parts = chunk : state.parts}, Nothing)
                Last -> (after{parts = []}, Just (Just (ByteString.concat (reverse (chunk : state.parts)))))
                Close -> (after{finished = True}, Just Nothing)
        | otherwise = do
            bytes <- cutWhenGone (Socket.recv connection.socket 65536)
            if ByteString.null bytes then throwIO Cut else pure (state{unread = state.unread <> bytes}, Nothing)
      where
        (sizeBytes, afterSize) = ByteString.splitAt 2 state.unread
        size = ByteString.foldl' (\total byte -> total * 256 + fromIntegral byte) 0 sizeBytes
        (sealed, unread) = ByteString.splitAt size afterSize

partOf :: Word8 -> Maybe Part
partOf byte = toEnum (fromIntegral byte) <$ guard (fromIntegral byte <= fromEnum (maxBound :: Part))

-- | Tells the other end that the conversation is over, and closes the socket.
close :: Connection -> IO ()
close connection = handleJust (\failure -> guard (failure == Cut)) pure (sendFrames connection \cipher -> Nothing <$ frame cipher Close ByteString.empty) `finally` Socket.close connection.socket

-- | So many bytes from the socket.
exactly :: Socket -> Int -> IO ByteString
exactly socket size = ByteString.concat <$> go size
  where
    go 0 = pure []
    go left = do
        bytes <- cutWhenGone (Socket.recv socket left)
        if ByteString.null bytes then throwIO Cut else (bytes :) <$> go (left - ByteString.length bytes)

sendAll :: Socket -> ByteString -> IO ()
sendAll socket bytes = unless (ByteString.null bytes) (cutWhenGone (Socket.sendAll socket bytes))

cutWhenGone :: IO result -> IO result
cutWhenGone = handleJust (\(failure :: IOException) -> guard (failure.ioe_type == ResourceVanished)) (const (throwIO Cut))
