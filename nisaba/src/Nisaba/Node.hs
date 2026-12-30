-- | The tree that XML and HTML are read as.
module Nisaba.Node (
    Node (..),
    children,
    attribute,
    descendants,
    outermost,
    named,
    textOf,
    toValue,
) where

import Data.Aeson (Value, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char qualified as Char
import Data.Text (Text)
import Data.Text qualified as Text

-- | An element, with its name, its attributes and what is in it, or text.
data Node = Element Text [(Text, Text)] [Node] | Content Text
    deriving (Eq, Show)

children :: Node -> [Node]
children = \case
    Element _ _ inside -> inside
    Content _ -> []

attribute :: Text -> Node -> Maybe Text
attribute key = \case
    Element _ attributes _ -> lookup key attributes
    Content _ -> Nothing

-- | The nodes and all that is in them, in the order of the text.
descendants :: [Node] -> [Node]
descendants = concatMap \node -> node : descendants (children node)

-- | The nodes that the condition holds for, without what is in them.
outermost :: (Node -> Bool) -> [Node] -> [Node]
outermost wanted = concatMap \node -> if wanted node then [node] else outermost wanted (children node)

named :: Text -> [Node] -> [Node]
named name = filter \case
    Element other _ _ -> other == name
    Content _ -> False

textOf :: Node -> Text
textOf = \case
    Content text -> text
    Element _ _ inside -> foldMap textOf inside

-- | An element as @{"tag", "attributes", "children"}@, and text as a string. The line breaks and indentation between elements are left out.
toValue :: Node -> Value
toValue = \case
    Content text -> Aeson.String text
    Element name attributes inside ->
        Aeson.object
            [ "tag" .= name
            , "attributes" .= KeyMap.fromListWith (\_ first -> first) [(Key.fromText key, Aeson.String value) | (key, value) <- attributes]
            , "children" .= map toValue (filter (not . isLayout) inside)
            ]
  where
    isLayout = \case
        Content text -> Text.all Char.isSpace text && Text.any (== '\n') text
        Element{} -> False
