-- | One HTTP request, with every way it can fail as a reason.
module Merkavah.Web.HTTP (
    Answer (..),
    send,
    socketManager,
) where

import Control.Exception qualified as Exception
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.Internal qualified as HTTP.Internal
import Network.HTTP.Types qualified as HTTP.Types
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket.ByteString
import System.Timeout qualified as Timeout

-- | What came of a request, and the URL that its last redirect led to.
data Answer = Answer {url :: Text, status :: Int, headers :: HTTP.Types.ResponseHeaders, body :: ByteString}

-- | The answer to the request, prepared by the function, if all of it comes within so many seconds.
send :: Int -> HTTP.Manager -> Text -> (HTTP.Request -> HTTP.Request) -> IO (Either Text Answer)
send seconds manager url prepare =
    Timeout.timeout (seconds * 1_000_000) (Exception.tryJust failing asked) >>= \case
        Nothing -> pure (Left ("no answer within " <> Text.pack (show seconds) <> " s"))
        Just (Left failure) -> pure (Left failure)
        Just (Right answer) -> pure answer
  where
    -- what cuts the body off comes as it is
    failing failure
        | Just known <- Exception.fromException failure = Just (reason known)
        | Just cut <- Exception.fromException failure = Just (Text.pack (Exception.displayException (cut :: Exception.IOException)))
        | otherwise = Nothing
    asked = do
        request <- HTTP.parseRequest (Text.unpack url)
        HTTP.withResponseHistory (prepare request){HTTP.responseTimeout = HTTP.responseTimeoutNone} manager \history -> do
            let response = HTTP.hrFinalResponse history
            body <- HTTP.brReadSome (HTTP.responseBody response) (maximumBytes + 1)
            pure
                if ByteString.Lazy.length body > fromIntegral maximumBytes
                    then Left ("longer than " <> Text.pack (show (maximumBytes `div` 2 ^ (20 :: Int))) <> " MiB")
                    else
                        Right
                            Answer
                                { url = Text.pack (show (HTTP.getUri (HTTP.hrFinalRequest history)))
                                , status = HTTP.Types.statusCode (HTTP.responseStatus response)
                                , headers = HTTP.responseHeaders response
                                , body = ByteString.Lazy.toStrict body
                                }

maximumBytes :: Int
maximumBytes = 50 * 2 ^ (20 :: Int)

reason :: HTTP.HttpException -> Text
reason = \case
    HTTP.InvalidUrlException _ why -> "not a URL: " <> Text.pack why
    HTTP.HttpExceptionRequest _ content -> case content of
        HTTP.ConnectionFailure failure -> thrown failure
        HTTP.InternalException failure -> thrown failure
        HTTP.TooManyRedirects _ -> "too many redirects"
        _ -> Text.pack (show content)
  where
    thrown = Text.pack . Exception.displayException

-- | A manager whose every connection is to the Unix socket, whatever host a request names.
socketManager :: FilePath -> IO HTTP.Manager
socketManager path = HTTP.newManager (HTTP.managerSetProxy HTTP.noProxy HTTP.defaultManagerSettings{HTTP.managerRawConnection = pure \_ _ _ -> connect})
  where
    connect = do
        socket <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
        Socket.connect socket (Socket.SockAddrUnix path) `Exception.onException` Socket.close socket
        HTTP.Internal.makeConnection (Socket.ByteString.recv socket 32768) (Socket.ByteString.sendAll socket) (Socket.close socket)
