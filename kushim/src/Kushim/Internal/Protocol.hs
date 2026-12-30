-- | What the two ends of a remote ledger say to each other. The client sends a request and waits for its reply, one at a time; the first request of a transaction begins it.
module Kushim.Internal.Protocol (Request (..), writes, Message (..), Reply (..), tell, hear, read) where

import Codec.Serialise (Serialise, deserialiseOrFail, serialise)
import Control.Exception (throwIO)
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Facetious (Connection)
import Facetious qualified
import GHC.Generics (Generic)
import Kushim.Event (Entry, Event, LedgerError, Mark, Ref)
import Kushim.Internal.Transaction (Sight)
import Kushim.Where (Where)
import Prelude hiding (read)

-- | A step of a transaction, or its end.
data Request
    = Append (Maybe Ref) Event
    | Include Entry
    | MoveMark Mark Ref
    | Lookup Mark
    | Marks
    | Get Ref
    | Query Where
    | Look Sight
    | Commit
    | -- | It came to `Kushim.retry`. The reply is `RunAgain`, once the ledger has changed.
      Wait
    deriving stock (Generic)
    deriving anyclass (Serialise)

-- | Whether a commit after it leaves something in the ledger.
writes :: Request -> Bool
writes = \case
    Append{} -> True
    Include{} -> True
    MoveMark{} -> True
    _ -> False

-- | What the service sends.
data Message
    = Replied Reply
    | -- | It is still there, and the reply is to come. The client skips one that crosses with the reply.
      Alive
    deriving stock (Generic)
    deriving anyclass (Serialise)

data Reply
    = -- | What the step gave, which `read` reads as the type that the step has.
      Answer ByteString
    | -- | What the transaction did is undone, and a new run of it has begun.
      RunAgain
    | -- | The transaction is undone and over.
      Failed LedgerError
    deriving stock (Generic)
    deriving anyclass (Serialise)

tell :: (Serialise message) => Connection -> message -> IO ()
tell connection = Facetious.send connection . Lazy.toStrict . serialise

-- | The other end's next message, or `Nothing` if it has closed the connection.
hear :: (Serialise message) => Connection -> IO (Maybe message)
hear connection = Facetious.receive connection >>= traverse (read . Lazy.fromStrict)

read :: (Serialise value) => ByteString -> IO value
read = either throwIO pure . deserialiseOrFail
