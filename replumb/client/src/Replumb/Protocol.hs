-- | What a client and the process that has its sessions say to each other. Each connection is one conversation: the client says what about, and what follows depends on that.
module Replumb.Protocol (SessionName, Home (..), Request (..), Attached (..), Wanted (..), SessionFailure (..), answering, answer, tell, hear, heard) where

import Codec.Serialise (Serialise, deserialiseOrFail, serialise)
import Control.Exception (Exception (..), SomeException, throwIO, try)
import Data.ByteString.Lazy qualified as Lazy
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import Facetious (Connection, ConnectionFailure (..), receive, send)
import GHC.Generics (Generic)
import Replumb.Client (Code, StatementName)
import Replumb.Snapshot (Hash, Snapshot)

type SessionName = Text

-- | Where a session's statements run at first, and the environment of their commands.
data Home = Home {directory :: FilePath, environment :: Map String String}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

data Request
    = -- | Has the session made from the snapshot, unless there is one of this name. The answer is `Attached`, and then the hash of each value that the session comes to need, to which the client answers with the bytes if it has them. The client has the session for as long as the conversation lasts.
      Attach SessionName Home Snapshot
    | -- | The answer is `()`, once the statement has started.
      Start SessionName StatementName Code
    | -- | Whether there is such a statement.
      Find SessionName StatementName
    | -- | The answer is `()`, and then the statement's output, a chunk at a time, and nothing.
      Output SessionName StatementName
    | -- | The statement's result, once it has ended.
      Result SessionName StatementName
    | -- | These have `()` for an answer.
      Stop SessionName StatementName
    | Forget SessionName StatementName
    | End SessionName
    | -- | The answer is a snapshot.
      Snapshot SessionName
    deriving stock (Generic)
    deriving anyclass (Serialise)

-- | Whether the session had been running.
newtype Attached = Attached {running :: Bool}
    deriving newtype (Serialise)

newtype Wanted = Wanted Hash
    deriving newtype (Serialise)

-- | Why the other end couldn't do what it was asked.
newtype SessionFailure = SessionFailure Text
    deriving newtype (Serialise)

instance Show SessionFailure where
    show (SessionFailure why) = Text.unpack why

instance Exception SessionFailure

-- | Answers with what the action gives, or with why it failed.
answering :: (Serialise result) => Connection -> IO result -> IO ()
answering connection action =
    try action >>= \outcome -> tell connection case outcome of
        Right result -> Right result
        Left failure -> Left (SessionFailure (Text.pack (displayException (failure :: SomeException))))

-- | What the other end gives to `answering`. Throws why it failed.
answer :: (Serialise result) => Connection -> IO result
answer connection = heard connection >>= either (throwIO @SessionFailure) pure

tell :: (Serialise message) => Connection -> message -> IO ()
tell connection = send connection . Lazy.toStrict . serialise

-- | The other end's next message, or nothing if it has closed the connection.
hear :: (Serialise message) => Connection -> IO (Maybe message)
hear connection = receive connection >>= traverse (either throwIO pure . deserialiseOrFail . Lazy.fromStrict)

-- | The other end's next message. An end of the conversation is a failure.
heard :: (Serialise message) => Connection -> IO message
heard connection = hear connection >>= maybe (throwIO Cut) pure
