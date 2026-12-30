-- | What an event's contents determine: the ref of the event, and its links.
module Kushim.Internal.Payload (refOf, linksIn) where

import BLAKE3 qualified
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Kushim.Event (Body (..), Event (..), Ref (..), refsIn)

-- | The ref of an event with this parent. Bytes are a part after the header, where a text has none, so that no text has the ref of the same bytes.
refOf :: Maybe Ref -> Event -> Ref
refOf parent event = hashOf (concatMap part (map encodeUtf8 texts <> [bytes | Bytes bytes <- [event.body]]))
  where
    texts = maybe "" (\(Ref hash) -> hash) parent : event.kind : event.text : concat [[name, value] | (name, value) <- Map.toAscList event.header]

hashOf :: [ByteString] -> Ref
hashOf bytes = Ref (Text.pack (show (BLAKE3.hash @BLAKE3.DEFAULT_DIGEST_LEN @(BLAKE3.Digest BLAKE3.DEFAULT_DIGEST_LEN) Nothing bytes)))

-- | Each part is hashed after its length, so that no two lists hash the same bytes.
part :: ByteString -> [ByteString]
part bytes = [Lazy.toStrict (Builder.toLazyByteString (Builder.word64BE (fromIntegral (ByteString.length bytes)))), bytes]

-- | Every ref in an event, with the name of the field that it is in.
linksIn :: Event -> Set (Text, Ref)
linksIn event = Set.fromList [(name, ref) | (name, value) <- ("body", event.text) : Map.toList event.header, ref <- refsIn value]
