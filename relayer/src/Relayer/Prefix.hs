-- | The chain of hashes that names each prefix of a conversation, so that a request can be matched to the session that is already at one.
--
-- A prefix's hash covers what a session is launched with (model, system prompt, tools) and the messages in order. A message counts as the CLI's session can tell it: thinking blocks, which clients drop and the session keeps, and the order of keys in the JSON, don't.
--
-- Meant to be imported qualified, as @Prefix@.
module Relayer.Prefix (
    Hash (bytes),
    prefixes,
    extend,
    conversation,
) where

import Crypto.Hash qualified as Hash
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding qualified as ByteArray.Encoding
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.Ord qualified as Ord
import Data.Text (Text)
import Data.Text.Encoding qualified as Text.Encoding
import Data.UUID qualified as UUID
import Database.SQLite.Simple.ToField qualified as SQLite
import Relayer.Messages qualified as Messages

-- | The hash of a prefix.
newtype Hash = Hash {bytes :: ByteString.ByteString}
    deriving (Eq, Ord, Show)
    deriving (SQLite.ToField) via ByteString.ByteString

instance Aeson.ToJSON Hash where
    toJSON = Aeson.String . Text.Encoding.decodeASCII . ByteArray.Encoding.convertToBase ByteArray.Encoding.Base16 . (.bytes)

instance Aeson.FromJSON Hash where
    parseJSON = Aeson.withText "hash" (either fail (pure . Hash) . ByteArray.Encoding.convertFromBase ByteArray.Encoding.Base16 . Text.Encoding.encodeUtf8)

instance Aeson.ToJSONKey Hash

instance Aeson.FromJSONKey Hash

-- | The hashes of the request's prefixes: the first is the empty prefix, the one after it the first message, and the last the whole conversation.
prefixes :: Messages.Request -> [Hash]
prefixes request = scanl extend (launch request) request.messages

-- | What a conversation keeps as it grows: how it was launched, and its first message.
conversation :: Messages.Request -> Maybe UUID.UUID
conversation request = case prefixes request of
    _ : first : _ -> UUID.fromByteString (ByteString.Lazy.fromStrict (ByteString.take 16 first.bytes))
    _ -> Nothing

launch :: Messages.Request -> Hash
launch request =
    hashed "" $
        Aeson.object
            [ "model" .= request.model
            , "system" .= request.system
            , "tools" .= (map Messages.toolValue request.tools <> Foldable.toList request.wait)
            ]

-- | The prefix that the message follows.
extend :: Hash -> Messages.Message -> Hash
extend (Hash before) message = hashed before (Aeson.object ["role" .= role, "content" .= (Messages.blockValue <$> filter visible message.content)])
  where
    role :: Text
    role = case message.role of
        Messages.User -> "user"
        Messages.Assistant -> "assistant"
    visible = \case
        Messages.ThinkingBlock{} -> False
        Messages.RedactedThinkingBlock{} -> False
        _ -> True

hashed :: ByteString.ByteString -> Aeson.Value -> Hash
hashed before value = Hash (ByteArray.convert (Hash.hashlazy (ByteString.Lazy.fromStrict before <> canonical value) :: Hash.Digest Hash.SHA256))

canonical :: Aeson.Value -> ByteString.Lazy.ByteString
canonical = \case
    Aeson.Object object -> "{" <> ByteString.Lazy.intercalate "," [Aeson.encode (Aeson.Key.toText key) <> ":" <> canonical value | (key, value) <- List.sortBy (Ord.comparing fst) (Aeson.KeyMap.toList object)] <> "}"
    Aeson.Array array -> "[" <> ByteString.Lazy.intercalate "," (canonical <$> Foldable.toList array) <> "]"
    other -> Aeson.encode other
