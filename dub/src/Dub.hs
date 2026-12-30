{-# LANGUAGE Trustworthy #-}

-- | How values show themselves to people and models: as Markdown, which a model reads, Discord gets and a copy takes.
--
-- > instance Display Task where
-- >     toMarkdown task = link (literal task.title) ("task:" <> task.id) <> " " <> literal task.state
module Dub (
    Display (..),
    module Dub.Key,
    module Dub.Markdown,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Dub.File (File)
import Dub.Key
import Dub.Markdown

class Display value where
    toMarkdown :: value -> Markdown

instance Display Markdown where
    toMarkdown = id

-- | A line as itself, and more than one as a code block, which keeps their indentation.
instance Display Text where
    toMarkdown text
        | Text.any (== '\n') (Text.dropWhileEnd (== '\n') text) = verbatim text
        | otherwise = literal text

instance Display File where
    toMarkdown = embed

instance Display Int where
    toMarkdown = literal . Text.show

instance Display Integer where
    toMarkdown = literal . Text.show

instance Display Double where
    toMarkdown = literal . Text.show

instance Display Bool where
    toMarkdown = literal . Text.show

-- | Of nothing: no text.
instance Display () where
    toMarkdown () = ""
