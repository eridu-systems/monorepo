-- | The names that messages on Discord have for an agent.
module Merkavah.Discord.Name (nameOf) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Haskcord (MessageID (..))
import Kushim (Ref (..))

-- | A message's name, which every event about it shows: its id alone gives it, so that an answer to a message has the name of that too.
nameOf :: MessageID -> Ref
nameOf (MessageID number) = Ref (Text.pack (show (hash (encodeUtf8 (Text.pack (show number))) :: Digest SHA256)))
