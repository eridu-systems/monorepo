-- | What a typed text finds.
module Replumb.Internal.Completion.Prefix (startingWith) where

import Data.Char (toLower)
import Data.List (isPrefixOf, partition)

-- | The values whose text starts with the prefix in any case, those with its case first.
startingWith :: String -> (a -> String) -> [a] -> [a]
startingWith prefix text values = fitting <> filter ((map toLower prefix `isPrefixOf`) . map toLower . text) others
  where
    (fitting, others) = partition ((prefix `isPrefixOf`) . text) values
