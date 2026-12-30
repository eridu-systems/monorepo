-- | `feedback-server HOST PORT SOCKET`: takes reports over HTTP, and hands each to `feedback-append` behind the socket.
module Main (main) where

import Codec.Serialise (deserialise, serialise)
import Control.Exception (bracket)
import Data.ByteString.Lazy qualified as Lazy
import Data.String (fromString)
import Feedback.Report (Report, Verdict)
import Feedback.Server (application)
import Network.Socket (Family (AF_UNIX), ShutdownCmd (ShutdownSend), SockAddr (SockAddrUnix), SocketType (Stream), close, connect, defaultProtocol, shutdown, socket)
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import System.Environment (getArgs)

main :: IO ()
main = do
    [host, port, path] <- getArgs
    application (handingTo path) >>= runSettings (setHost (fromString host) (setPort (read port) defaultSettings))

handingTo :: FilePath -> Report -> IO Verdict
handingTo path report = bracket (socket AF_UNIX Stream defaultProtocol) close \there -> do
    connect there (SockAddrUnix path)
    sendAll there (Lazy.toStrict (serialise report))
    shutdown there ShutdownSend
    let rest = recv there 4096 >>= \chunk -> if chunk == "" then pure [] else (chunk :) <$> rest
    deserialise . Lazy.fromChunks <$> rest
