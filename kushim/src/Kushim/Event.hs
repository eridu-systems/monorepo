-- | What a ledger holds: events, the refs that name them and the marks that point at them.
module Kushim.Event (
    Event (..),
    Body (..),
    Entry (..),
    Ref (..),
    written,
    refsIn,
    Mark (..),
    LedgerError (..),
) where

import Codec.CBOR.Decoding (TokenType (..), peekTokenType)
import Codec.Serialise (Serialise (..))
import Control.Exception (Exception (..))
import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import Data.Char (isHexDigit, isUpper)
import Data.Map.Strict (Map)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.ToField (ToField)
import GHC.Generics (Generic)
import GHC.Records (HasField (..))

-- | What happened: of what kind, with fields that say what about it, and a text or the bytes of a file. A time that matters is a field: the ledger records none of its own.
data Event = Event {kind :: Text, header :: Map Text Text, body :: Body}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

data Body = Text Text | Bytes ByteString
    deriving stock (Eq, Show)

instance IsString Body where
    fromString = Text . fromString

-- | A CBOR string of the one kind or the other. A program from before there were bytes reads and writes the same for a text, and can't read bytes.
instance Serialise Body where
    encode = \case
        Text text -> encode text
        Bytes bytes -> encode bytes
    decode =
        peekTokenType >>= \case
            TypeBytes -> Bytes <$> decode
            _ -> Text <$> decode

-- | @event.text@: the body, which is empty here if it is bytes.
instance HasField "text" Event Text where
    getField event = case event.body of
        Text text -> text
        Bytes _ -> ""

-- | An event in the ledger.
data Entry = Entry
    { ref :: Ref
    , parent :: Maybe Ref
    -- ^ The event that its branch had before it, if there is one. The ledger may not have it, as that of an event that was included from another.
    , event :: Event
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | The BLAKE3 hash, in hexadecimal, of an event's parent and of what it says, so an event has one ref, whichever ledgers it is in.
--
-- Where an event has one `written` in its header or its body, that is a link, which `Kushim.Where.links` finds.
newtype Ref = Ref Text
    deriving newtype (Eq, Ord, Show, FromField, ToField, ToJSON, FromJSON, Serialise)

-- | The ref as events have it in their text: @ref:9f3c…@.
written :: Ref -> Text
written (Ref hash) = "ref:" <> hash

-- | The refs that are written in a text, in their order.
refsIn :: Text -> [Ref]
refsIn text = [Ref hash | (_, found) <- Text.breakOnAll "ref:" text, let hash = Text.takeWhile isDigit' (Text.take 65 (Text.drop 4 found)), Text.length hash == 64]
  where
    isDigit' character = isHexDigit character && not (isUpper character)

-- | A name that points at an event, and can be moved. A branch is a mark that `Kushim.extend` moves; how far a reader has come is one that the reader moves.
newtype Mark = Mark {name :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (IsString, FromField, ToField, Serialise)

-- | What is wrong with a ledger, or with what was asked of it.
data LedgerError
    = -- | There is no such event.
      UnknownRef Ref
    | -- | Another version of kushim made the file, with this version of the schema.
      OtherSchema Int
    | -- | The service gives this client the ledger to read, and the transaction came to write.
      ReadOnly
    | -- | The event that was to be included has another ref than what it says.
      Forged Ref
    | -- | A transaction over a connection was undone, because a step of it took too long, the next one was too long in coming, or it kept other writers waiting for too long.
      LeaseExpired
    | -- | What SQLite said of a query, where the ledger is. A ledger on this machine throws sqlite-simple's own exceptions.
      Remote Text
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

instance Exception LedgerError where
    displayException = \case
        UnknownRef (Ref hash) -> "no event " <> Text.unpack hash
        OtherSchema version -> "another version of kushim made this ledger (schema " <> show version <> ")"
        ReadOnly -> "this client may only read the ledger"
        Forged (Ref hash) -> "what was given as event " <> Text.unpack hash <> " is another"
        LeaseExpired -> "the transaction was undone: it kept the ledger waiting too long"
        Remote reason -> "where the ledger is: " <> Text.unpack reason
