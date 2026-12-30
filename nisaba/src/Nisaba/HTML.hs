-- | HTML as a tree, read as leniently as browsers do: any text is a page.
module Nisaba.HTML (parse) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Nisaba.Internal.Tags (Tag (Close, Open), tags)
import Nisaba.Internal.Tags qualified as Tags
import Nisaba.Node (Node (..))

-- | The nodes of the HTML, names in small letters, without comments, scripts and styles.
parse :: Text -> [Node]
parse = fst . build [] . tags

build :: [Text] -> [Tag] -> ([Node], [Tag])
build _ [] = ([], [])
build open (tag : rest) = case tag of
    Tags.Content text -> prepend (Content text) (build open rest)
    Open name attributes
        | name `elem` voidElements -> prepend (Element name attributes []) (build open rest)
        | any (`elem` open) (closedBy name) && closesOpen name open -> ([], tag : rest)
        | otherwise ->
            let (inside, after) = build (name : open) rest
                left = case after of
                    Close end : others | end == name -> others
                    _ -> after
             in prepend (Element name attributes inside) (build open left)
    Close name
        | name `elem` open -> ([], tag : rest)
        | otherwise -> build open rest
  where
    prepend node (nodes, left) = (node : nodes, left)

closesOpen :: Text -> [Text] -> Bool
closesOpen name = maybe False (`elem` closedBy name) . listToMaybe . dropWhile (`notElem` (closedBy name <> boundaries))
  where
    boundaries = ["ul", "ol", "table", "dl", "div", "body"]

closedBy :: Text -> [Text]
closedBy = \case
    "li" -> ["li"]
    "p" -> ["p"]
    "td" -> ["td", "th"]
    "th" -> ["td", "th"]
    "tr" -> ["tr", "td", "th"]
    "dt" -> ["dt", "dd"]
    "dd" -> ["dt", "dd"]
    _ -> []

voidElements :: [Text]
voidElements = ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track", "wbr"]
