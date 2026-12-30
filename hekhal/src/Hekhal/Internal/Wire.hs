-- | What a `hekhal` client and its server say to each other over the socket: messages, each as a length and its encoding.
module Hekhal.Internal.Wire (
    Greeting (..),
    ToServer (..),
    ToClient (..),
    send,
    receive,
) where

import Control.Monad (when)
import Data.Binary (Binary)
import Data.Binary qualified as Binary
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Hekhal.Internal.Terminal.Link (Command, Incoming)
import Network.Socket (Socket)
import Network.Socket.ByteString qualified as Socket

-- | The first thing a client says: its terminal, directory and environment.
data Greeting = Greeting {directory :: FilePath, environment :: [(String, String)], trueColor :: Bool, size :: (Int, Int)}
    deriving stock (Generic)

instance Binary Greeting

-- | What a client says: who it is, what the terminal sent, or how the program it gave the terminal to ended (its exit code, or why it didn't run).
data ToServer = Greet Greeting | Terminal Incoming | HandedBack (Either Text Int)
    deriving stock (Generic)

instance Binary ToServer

-- | What a server says: what to write to the terminal, a program to run with the terminal to itself, that the session is over, and why if something went wrong.
data ToClient = Output ByteString | Handover Command | Finished (Maybe Text)
    deriving stock (Generic)

instance Binary ToClient

-- | Sends a message, which only one thread at a time may.
send :: (Binary message) => Socket -> message -> IO ()
send socket message = Socket.sendAll socket (LazyByteString.toStrict (Binary.encode (fromIntegral (LazyByteString.length body) :: Word32)) <> LazyByteString.toStrict body)
  where
    body = Binary.encode message

maximumFrameBytes :: Int
maximumFrameBytes = 64 * 1024 * 1024

-- | The next message, or nothing once the other end has closed the socket; throws an 'IOException' for a frame that is too large or doesn't decode.
receive :: (Binary message) => Socket -> IO (Maybe message)
receive socket =
    exactly 4 >>= \case
        Nothing -> pure Nothing
        Just header -> do
            let size = fromIntegral (Binary.decode (LazyByteString.fromStrict header) :: Word32)
            when (size > maximumFrameBytes) (ioError (userError "a frame is too large"))
            exactly size >>= traverse \body -> case Binary.decodeOrFail (LazyByteString.fromStrict body) of
                Right (_, _, message) -> pure message
                Left (_, _, problem) -> ioError (userError ("a frame doesn't decode: " <> problem))
  where
    exactly 0 = pure (Just ByteString.empty)
    exactly count =
        Socket.recv socket count >>= \case
            chunk | ByteString.null chunk -> pure Nothing
            chunk -> fmap (chunk <>) <$> exactly (count - ByteString.length chunk)
