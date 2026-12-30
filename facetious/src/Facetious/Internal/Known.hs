-- | Servers pinned on first contact, for a client that has a person to ask.
module Facetious.Internal.Known (
    connectKnown,
    meet,
) where

import Control.Exception (catch, throwIO)
import Control.Monad (unless)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Facetious.Internal.Address (Address, dial)
import Facetious.Internal.Connection (Connection, ConnectionFailure (..))
import Facetious.Internal.Handshake (connect)
import Facetious.Internal.Identity (Identity)
import Facetious.Internal.Names (Peer (..), addPeer, readPeers)
import Facetious.Internal.XWing (KeyPair)

-- | A connection to the server that the file of known servers has by this name, at the last address it has for it.
connectKnown :: FilePath -> Text -> KeyPair -> IO Connection
connectKnown known name keys = do
    peers <- called name known
    case listToMaybe (reverse [address | Peer{address = Just address} <- peers]) of
        Nothing -> throwIO (UnknownServer name)
        Just address -> pinned peers keys address

-- | A connection to a server at an address. If the file of known servers doesn't have the name, the function is asked whether to trust the identity that the server claims, and a yes adds it to the file with its address.
meet :: FilePath -> Text -> Address -> (Identity -> IO Bool) -> KeyPair -> IO Connection
meet known name address ask keys =
    called name known >>= \case
        [] ->
            pinned [] keys address `catch` \case
                UntrustedServer server -> do
                    agreed <- ask server
                    unless agreed (throwIO (UntrustedServer server))
                    let peer = Peer{name, identity = server, address = Just address}
                    addPeer known peer
                    pinned [peer] keys address
                failure -> throwIO failure
        peers -> pinned peers keys address

called :: Text -> FilePath -> IO [Peer]
called name known = filter ((== name) . (.name)) . fromMaybe [] <$> readPeers known

pinned :: [Peer] -> KeyPair -> Address -> IO Connection
pinned peers keys address = dial address >>= connect keys (`elem` map (.identity) peers)
