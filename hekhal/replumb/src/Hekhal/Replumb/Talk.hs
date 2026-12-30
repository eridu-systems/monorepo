-- | A connection to a program that has a Haskell session, `replumb-session`.
module Hekhal.Replumb.Talk (
    Talk (..),
    withSession,
    knownSessions,
    ownIdentity,
) where

import Codec.Serialise (deserialiseOrFail, serialise)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (STM, atomically, newTQueueIO, readTQueue, writeTQueue)
import Control.Exception (bracket, catch, throwIO)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Facetious (Connection, Peer (..), close, connect, connectKnown, identity, identityToText, loadKeyPair, readPeers, receive, send, userDirectory)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Stream))
import Network.Socket qualified as Socket
import Replumb.Wire (Reply, Request)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO (hGetLine)
import System.IO.Error (isEOFError)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), StdStream (..), proc, withCreateProcess)

-- | What to ask of a session, and what it says, until it says nothing more.
data Talk = Talk {ask :: Request -> IO (), answers :: STM (Maybe Reply)}

-- | Of a server that facetious knows by the name, or else of the program `$HEKHAL_SESSION` (`replumb-session`), which ends with the action.
withSession :: Maybe Text -> (Talk -> IO result) -> IO result
withSession server action = do
    directory <- userDirectory
    keys <- loadKeyPair (directory </> "identity")
    let talking open = bracket open close (`conversing` action)
    case server of
        Just name -> talking (connectKnown (directory </> "known") name keys)
        Nothing -> withSystemTempDirectory "hekhal-session" \place -> do
            let path = place </> "socket"
            program <- getEnv "HEKHAL_SESSION"
            withCreateProcess (proc program [path]){std_in = NoStream, std_out = CreatePipe} \_ said _ _ -> do
                -- it says so once it listens
                _ <- maybe (pure "") hGetLine said `catch` \failure -> throwIO (if isEOFError failure then userError "replumb-session ended as it started, and hekhal's standard error has what it said" else failure)
                socket <- Socket.socket AF_UNIX Stream Socket.defaultProtocol
                Socket.connect socket (SockAddrUnix path)
                talking (connect keys (== identity keys) socket)

conversing :: Connection -> (Talk -> IO result) -> IO result
conversing connection action = do
    said <- newTQueueIO
    let listening =
            receive connection >>= \message -> case deserialiseOrFail . ByteString.fromStrict <$> message of
                Just (Right reply) -> atomically (writeTQueue said (Just reply)) >> listening
                _ -> atomically (writeTQueue said Nothing)
    withAsync listening \_ -> action Talk{ask = send connection . ByteString.toStrict . serialise, answers = readTQueue said}

-- | Who this user is to a server, as its lists have it.
ownIdentity :: IO Text
ownIdentity = userDirectory >>= fmap (identityToText . identity) . loadKeyPair . (</> "identity")

-- | The names of the servers that facetious can reach.
knownSessions :: IO [Text]
knownSessions = do
    directory <- userDirectory
    peers <- readPeers (directory </> "known")
    pure [peer.name | peer@Peer{address = Just _} <- concat peers]
