-- | The type of Markdown, apart from what makes and reads it.
module Dub.Internal.Markdown (Markdown (..)) where

import Codec.Serialise (Serialise)
import Data.Aeson (FromJSON, ToJSON)
import Data.String (IsString)
import Data.Text (Text)

-- | Markdown, by its source. '<>' joins sources as they stand; blocks are joined by 'Dub.Markdown.blocks'.
newtype Markdown = Markdown Text
    deriving (Eq, Ord)
    deriving newtype (Show, IsString, Semigroup, Monoid, Serialise, ToJSON, FromJSON)
