-- | The version after ./barley-1.hs: a type's fields are the other way around, a function is gone and another gives something else.
module Barley (Field (..), Sack, weigh) where

import Barley.Hidden (Sack (..))
import Codec.Serialise (Serialise)
import GHC.Generics (Generic)

data Field = Field {depth :: Int, width :: Int} deriving (Show, Generic, Serialise)

weigh :: Sack -> Int
weigh (Sack size) = size * 1000
