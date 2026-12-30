-- | A type that is defined in a module which nothing outside the library can import.
module Barley.Hidden (Sack (..)) where

import Codec.Serialise (Serialise)
import GHC.Generics (Generic)

newtype Sack = Sack Int deriving (Show, Generic, Serialise)
