{-# LANGUAGE Trustworthy #-}

-- | Markdown as a tree, for what lays it out.
module Dub.Markdown.Tree (
    Block (..),
    Inline (..),
    Marker (..),
    Alignment (..),
    parse,
) where

import Dub.Internal.Parse
