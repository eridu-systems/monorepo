-- | Serialises a value as its JSON, for types that hold what has no other form.
module Merkavah.AsJSON (AsJSON (..)) where

import Codec.Serialise (Serialise (..))
import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson qualified as Aeson

-- | To derive 'Serialise' via.
newtype AsJSON value = AsJSON value

instance (ToJSON value, FromJSON value) => Serialise (AsJSON value) where
    encode (AsJSON value) = encode (Aeson.encode value)
    decode = decode >>= either fail (pure . AsJSON) . Aeson.eitherDecode
