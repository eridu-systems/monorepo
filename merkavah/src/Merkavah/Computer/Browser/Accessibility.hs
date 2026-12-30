-- | Chromium's accessibility tree as things.
module Merkavah.Computer.Browser.Accessibility (Nodes, Node (..), nodesOf, thingOf) where

import Data.Aeson (FromJSON, (.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Char qualified as Char
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Computer.Words (Kind (..), Thing (..))

data Node = Node
    { number :: Text
    , role, name, value :: Text
    , properties :: Map Text Text
    -- ^ As texts, @true@ among them.
    , children :: [Text]
    , element :: Maybe Int
    -- ^ The @backendNodeId@ of what it is in the document.
    }

type Nodes = Map Text Node

instance FromJSON Node where
    parseJSON = Aeson.withObject "node" \node -> do
        ignored <- node .: "ignored"
        role <- if ignored then pure "none" else textOf node "role"
        properties <- node .:? "properties" .!= [] >>= mapM (Aeson.withObject "property" \property -> (,) <$> property .: "name" <*> textOf property "value")
        Node <$> node .: "nodeId" <*> pure role <*> textOf node "name" <*> textOf node "value" <*> pure (Map.fromList properties) <*> node .:? "childIds" .!= [] <*> node .:? "backendDOMNodeId"
      where
        textOf :: Aeson.Object -> Aeson.Key -> Aeson.Types.Parser Text
        textOf object key =
            object .:? key >>= maybe (pure Nothing) (Aeson.withObject "value" (.:? "value")) >>= \given ->
                pure case given of
                    -- Icon fonts have their pictures in the private use area.
                    Just (Aeson.String text) -> Text.filter ((/= Char.PrivateUse) . Char.generalCategory) text
                    Just (Aeson.Bool truth) -> if truth then "true" else "false"
                    Just (Aeson.Number number) -> Text.pack (either (show @Double) (show @Integer) (floatingOrInteger number))
                    _ -> ""
        floatingOrInteger number = let whole = truncate number in if fromInteger whole == number then Right whole else Left (realToFrac number)

nodesOf :: [Node] -> Nodes
nodesOf nodes = Map.fromList [(node.number, node) | node <- nodes]

-- | The document as a thing, given what is in its frames and what each element is held by.
thingOf :: Map Int (Thing grip) -> (Int -> grip) -> Nodes -> Thing grip
thingOf inside hold nodes = case filter (\node -> not (Set.member node.number below)) (Map.elems nodes) of
    root : _ -> go 0 root
    [] -> Thing{kind = Block, name = "", states = [], grip = hold 0, children = []}
  where
    below = Set.fromList (concatMap (.children) (Map.elems nodes))
    go around node = Thing{kind, name = if kind == Plain then node.name else Text.unwords (Text.words node.name), states, grip = hold (Maybe.fromMaybe around node.element), children}
      where
        within = childrenOf node
        children
            | Just document <- node.element >>= (`Map.lookup` inside) = [document]
            | node.role == "heading" = Thing{kind = Plain, name = "# ", states = [], grip = hold here, children = []} : below'
            | otherwise = below'
        here = Maybe.fromMaybe around node.element
        below' = map (go here) (filter (not . isNothingToSay node) within)
        (kind, states) = kindOf node (concatMap options within)
    childrenOf node = Maybe.mapMaybe (`Map.lookup` nodes) node.children
    options node
        | node.role == "option" = [node.name]
        | otherwise = concatMap options (childrenOf node)
    -- A link has the name of the picture that is all of it.
    isNothingToSay parent node = node.role `elem` ["InlineTextBox", "MenuListPopup"] || node.role == "image" && (Text.null node.name || parent.role `elem` ["link", "button"])

-- | What a node is, and what is to be said of it, given the choices below it.
kindOf :: Node -> [Text] -> (Kind, [Text])
kindOf node options = case node.role of
    "StaticText" -> (Plain, [])
    "ListMarker" -> (Plain, [])
    role
        | role `elem` ["none", "strong", "emphasis", "code", "mark", "superscript", "subscript", "time", "Abbr", "LabelText", "insertion", "deletion", "cell", "gridcell", "columnheader", "rowheader", "LayoutTableCell"] -> (Inline, [])
        | role `elem` ["row", "LayoutTableRow"] -> (Row, [])
        | role `elem` ["link", "button", "option", "radio", "switch", "tab", "menuitem", "treeitem"] -> (Control role, states)
        | role `elem` ["checkbox", "menuitemcheckbox", "menuitemradio"] -> (Control "checkbox", states)
        | role == "image" -> (Control "image", [])
        | role == "Canvas" -> (Control "canvas", ["only `look` shows it"])
        | role == "DisclosureTriangle" -> (Control "fold", states)
        | role `elem` ["textbox", "searchbox", "spinbutton", "slider", "Date", "DateTime", "InputTime", "ColorWell"] || is "editable" "richtext" && is "focusable" "true" -> (Field "field" node.value, states)
        | role == "combobox" -> if null options then (Field "field" node.value, states) else (Field "choice" node.value, choices : filter (/= "folded") states)
    _ -> (Block, [])
  where
    is property expected = Map.lookup property node.properties == Just expected
    choices = "of " <> Text.intercalate " / " (take 12 options) <> if length options > 12 then " / … " <> Text.pack (show (length options - 12)) <> " more" else ""
    states = [said | (property, value, said) <- telling, is property value]
    telling = [("checked", "true", "on"), ("checked", "mixed", "partly on"), ("checked", "false", "off"), ("pressed", "true", "pressed"), ("selected", "true", "selected"), ("expanded", "true", "open"), ("expanded", "false", "folded"), ("disabled", "true", "disabled"), ("invalid", "true", "invalid"), ("focused", "true", "focused")] :: [(Text, Text, Text)]
