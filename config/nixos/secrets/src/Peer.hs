-- | Who is at the other end of a connection on the loopback.
module Peer (userOf) where

import Control.Exception (IOException, try)
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.Socket (PortNumber, SockAddr (..), tupleToHostAddress)
import System.Posix.User (getUserEntryForID, userName)
import Text.Printf (printf)

-- | The user whose socket it is, as the kernel says, given the peer's address and our port on 127.0.0.1.
userOf :: PortNumber -> SockAddr -> IO (Maybe Text)
userOf port = \case
    SockAddrInet peerPort peer -> do
        sockets <- Char8.lines <$> Char8.readFile "/proc/net/tcp"
        let ends = [written peer peerPort, written (tupleToHostAddress (127, 0, 0, 1)) port]
            -- a socket that its process has closed has inode 0, and says that it is root's
            owners = [user | line <- sockets, _ : local : remote : _ : _ : _ : _ : user : _ : inode : _ <- [Char8.words line], [local, remote] == ends, inode /= "0"]
        case Char8.readInt =<< listToMaybe owners of
            Just (user, "") -> either (\(_ :: IOException) -> Nothing) (Just . Text.pack . userName) <$> try (getUserEntryForID (fromIntegral user))
            _ -> pure Nothing
    _ -> pure Nothing
  where
    written address number = Char8.pack (printf "%08X:%04X" address (fromIntegral number :: Int))
