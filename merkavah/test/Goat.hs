-- | A picture, as ledgers have it.
module Goat (goat, goat64, asBase64, asBytes, pngOf) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Kushim (Event (..))
import Kushim qualified

-- | A PNG of 4 by 4 pixels.
goat :: ByteString
goat = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\x04\0\0\0\x04\x08\x02\0\0\0&\x93\t)\0\0\0\x15IDATx\xda\x63\&81M\x03\x88\xe4\xa2\x16\0\x11\x03q\x1c\0+\xf2\x14\xf1\xd7S\x19\x8e\0\0\0\0IEND\xae\x42`\x82"

goat64 :: Text
goat64 = "iVBORw0KGgoAAAANSUhEUgAAAAQAAAAECAIAAAAmkwkpAAAAFUlEQVR42mM4MU0DiOSiFgARA3EcACvyFPHXUxmOAAAAAElFTkSuQmCC"

-- | As older ledgers have it, and as bytes.
asBase64, asBytes :: Event
asBase64 = Event{kind = ".blob", header = Map.singleton "type" "image/png", body = Kushim.Text goat64}
asBytes = asBase64{body = Kushim.Bytes goat}

-- | The beginning and the end of a PNG of 4 by 4 pixels, and this between them.
pngOf :: ByteString -> ByteString
pngOf inside = ByteString.take 24 goat <> inside <> "IEND\xae\x42`\x82"
