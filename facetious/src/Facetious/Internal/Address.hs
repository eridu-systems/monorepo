-- | Where a server listens.
module Facetious.Internal.Address (
    Address (..),
    addressToText,
    addressFromText,
    dial,
    listenAt,
) where

import Codec.Serialise (Serialise)
import Control.Exception (bracketOnError, throwIO, try)
import Control.Monad (when)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Foreign.C.Error (Errno (..), eCONNREFUSED)
import GHC.Generics (Generic)
import GHC.IO.Exception (IOException (ioe_errno))
import Network.Socket (Family (AF_UNIX), HostName, ServiceName, SockAddr (SockAddrUnix), Socket, SocketType (Stream))
import Network.Socket qualified as Socket
import System.Directory (removeFile)

data Address = UnixSocket FilePath | TCP HostName ServiceName
    deriving stock (Eq, Ord, Show, Generic)

instance Serialise Address

-- | An absolute path, or a host and a port with a colon between them.
addressToText :: Address -> Text
addressToText = \case
    UnixSocket path -> Text.pack path
    TCP host port
        | ':' `elem` host -> "[" <> Text.pack host <> "]:" <> Text.pack port
        | otherwise -> Text.pack host <> ":" <> Text.pack port

addressFromText :: Text -> Maybe Address
addressFromText text
    | "/" `Text.isPrefixOf` text, Text.all (/= '\n') text = Just (UnixSocket (Text.unpack text))
    | Just host <- hostOf (Text.dropEnd 1 before), not (Text.null port), Text.all isDigit port = Just (TCP (Text.unpack host) (Text.unpack port))
    | otherwise = Nothing
  where
    (before, port) = Text.breakOnEnd ":" text
    hostOf host
        | Just inside <- Text.stripPrefix "[" host >>= Text.stripSuffix "]" = Just inside
        | Text.null host || Text.any (`elem` (":/ \t\n" :: String)) host = Nothing
        | otherwise = Just host

-- | A socket that is connected to the address. Throws the 'IOException' of the last way there.
dial :: Address -> IO Socket
dial = \case
    UnixSocket path -> opened AF_UNIX Socket.defaultProtocol (SockAddrUnix path)
    TCP host port -> Socket.getAddrInfo (Just Socket.defaultHints{Socket.addrSocketType = Stream}) (Just host) (Just port) >>= firstOf
  where
    firstOf = \case
        [] -> ioError (userError "the host has no address")
        way : others ->
            try (opened (Socket.addrFamily way) (Socket.addrProtocol way) (Socket.addrAddress way)) >>= \case
                Right socket -> pure socket
                Left (failure :: IOException) -> if null others then throwIO failure else firstOf others
    opened family protocol address = bracketOnError (Socket.socket family Stream protocol) Socket.close \socket -> do
        Socket.connect socket address
        -- a machine that is gone, or that slept, is found out within a minute
        when (family /= AF_UNIX) do
            Socket.setSocketOption socket Socket.KeepAlive 1
            Socket.setSocketOption socket (Socket.SockOpt 6 4) 20
            Socket.setSocketOption socket (Socket.SockOpt 6 5) 10
            Socket.setSocketOption socket Socket.UserTimeout 40_000
        pure socket

-- | A socket that listens at the address. A Unix socket that nothing listens at any more is replaced.
listenAt :: Address -> IO Socket
listenAt = \case
    UnixSocket path -> do
        abandoned <- either (\(failure :: IOException) -> isRefused failure) (const False) <$> try (dial (UnixSocket path) >>= Socket.close)
        when abandoned (removeFile path)
        listening AF_UNIX Socket.defaultProtocol (SockAddrUnix path)
    TCP host port ->
        Socket.getAddrInfo (Just Socket.defaultHints{Socket.addrFlags = [Socket.AI_PASSIVE], Socket.addrSocketType = Stream}) (Just host) (Just port) >>= \case
            way : _ -> listening (Socket.addrFamily way) (Socket.addrProtocol way) (Socket.addrAddress way)
            [] -> ioError (userError "the host has no address")
  where
    isRefused failure = ioe_errno failure == Just refused
    Errno refused = eCONNREFUSED
    listening family protocol address = bracketOnError (Socket.socket family Stream protocol) Socket.close \socket -> do
        Socket.withFdSocket socket Socket.setCloseOnExecIfNeeded
        when (family /= AF_UNIX) (Socket.setSocketOption socket Socket.ReuseAddr 1)
        Socket.bind socket address
        Socket.listen socket Socket.maxListenQueue
        pure socket
