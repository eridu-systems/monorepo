-- | A library whose next version (./barley-2.hs) breaks what uses it.
module Barley (Field (..), Sack, harvest, weigh) where

import Barley.Hidden (Sack (..))
import Codec.Serialise (Serialise)
import GHC.Generics (Generic)

data Field = Field {width :: Int, depth :: Int} deriving (Show, Generic, Serialise)

harvest :: Field -> Sack
harvest field = Sack (field.width * field.depth)

weigh :: Sack -> Int
weigh (Sack size) = size
