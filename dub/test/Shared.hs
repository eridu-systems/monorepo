{-# LANGUAGE Safe #-}
{-# LANGUAGE NoDerivingVia #-}
{-# LANGUAGE NoGeneralizedNewtypeDeriving #-}
{-# LANGUAGE NoTemplateHaskell #-}

-- | Values with instances of 'Display', in a Safe module, as those that agents share are.
module Shared (Name (..)) where

import Data.Text (Text)
import Dub
import Dub.File ()
import Dub.Markdown.Tree ()

newtype Name = Name Text
    deriving (Eq)

instance Display Name where
    toMarkdown (Name name) = "*" <> literal name <> "*"
