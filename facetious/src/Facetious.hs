-- | Connections between identities. Both ends of every connection prove who they are, over a Unix socket too, where many identities share a user; a service decides in code what each identity gets of it, its facet.
--
-- > keys <- loadKeyPair (stateDirectory </> "identity")
-- > serve Listener{keys, socket} (\client -> pure (if client == operator then Just Everything else Nothing)) \facet connection -> …
-- >
-- > connection <- connect keys (== "server's identity") socket
-- > send connection "hello"
--
-- An identity whose key is lost is replaced: make a new key, and change the lines that name the old one.
module Facetious (
    -- * Identities
    Identity,
    identityToText,
    identityFromText,
    KeyPair,
    loadKeyPair,
    newKeys,
    identity,
    userDirectory,

    -- * Names
    Names,
    readNames,
    addName,
    nameOf,
    Peer (..),
    readPeers,
    Address (..),
    addressToText,
    addressFromText,

    -- * Connecting
    connect,
    connectKnown,
    meet,

    -- * Serving
    Listener (..),
    listenAt,
    dial,
    serve,

    -- * Conversing
    Connection,
    ConnectionFailure (..),
    send,
    receive,
    close,
) where

import Facetious.Internal.Address (Address (..), addressFromText, addressToText, dial, listenAt)
import Facetious.Internal.Connection (Connection, ConnectionFailure (..), close, receive, send)
import Facetious.Internal.Handshake (connect)
import Facetious.Internal.Identity (Identity, identity, identityFromText, identityToText, loadKeyPair, userDirectory)
import Facetious.Internal.Known (connectKnown, meet)
import Facetious.Internal.Names (Names, Peer (..), addName, nameOf, readNames, readPeers)
import Facetious.Internal.Serve (Listener (..), serve)
import Facetious.Internal.XWing (KeyPair, newKeys)
