-- | The operator's way to the store: a socket that takes one line of JSON and gives one.
module Operator (serveOperator, ask) where

import Control.Concurrent (forkIO)
import Control.Exception (bracket, finally)
import Control.Monad (forever, when)
import Data.Aeson (FromJSON, ToJSON, decodeStrict, encode)
import Data.Bifunctor (first)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Network.Socket
import System.Directory (doesPathExist, removeFile)
import System.IO (Handle, IOMode (ReadWriteMode), hClose)

import Secret (Refusal (Unreadable), explain)
import Store

-- | Whoever may open the socket may ask, which its mode decides.
serveOperator :: Store -> FilePath -> IO ()
serveOperator store path = do
    old <- doesPathExist path
    when old (removeFile path)
    bracket (socket AF_UNIX Stream defaultProtocol) close \listening -> do
        bind listening (SockAddrUnix path)
        listen listening 8
        forever do
            (asking, _) <- accept listening
            handle <- socketToHandle asking ReadWriteMode
            forkIO (serve handle `finally` hClose handle)
  where
    serve handle = receive handle >>= maybe (pure (Left Unreadable)) (answer store) >>= send handle . first explain

-- | What came of the command, or why it isn't done.
ask :: FilePath -> Command -> IO (Maybe (Either Text [Known]))
ask path command = bracket (socket AF_UNIX Stream defaultProtocol) close \asking -> do
    connect asking (SockAddrUnix path)
    bracket (socketToHandle asking ReadWriteMode) hClose \handle -> send handle command >> receive handle

send :: (ToJSON a) => Handle -> a -> IO ()
send handle said = Char8.hPutStrLn handle (Lazy.toStrict (encode said))

receive :: (FromJSON a) => Handle -> IO (Maybe a)
receive handle = decodeStrict <$> Char8.hGetLine handle
