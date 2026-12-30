-- | An HTML page as Markdown: its title, its main content (the @main@ element, or one with @role=main@, or the body) with links absolute, and the images, videos and audio it shows as image embeds.
module Merkavah.Web.HTML (
    Document (..),
    pageMarkdown,
    markdown,
) where

import Data.Char qualified as Char
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.URI qualified as URI
import Nisaba.HTML qualified as HTML
import Nisaba.Node (Node (..), attribute, children, descendants, named, textOf)

-- | A page as markdown.
data Document = Document {title :: Maybe Text, text :: Text}
    deriving (Eq, Show)

-- | The page of the title and the HTML, as markdown.
pageMarkdown :: Text -> Text -> Document
pageMarkdown html pageURL =
    Document
        { title = listToMaybe (named "title" everything) >>= nonEmpty . Text.strip . textOf
        , text = markdown (maybe pageURL (resolvedFrom pageURL) (listToMaybe (mapMaybe (attribute "href") (named "base" everything)))) content
        }
  where
    nodes = HTML.parse html
    everything = descendants nodes
    nonEmpty text = if Text.null text then Nothing else Just text
    content = case (named "main" everything, filter ((== Just "main") . attribute "role") everything, named "body" everything) of
        (found : _, _, _) -> children found
        (_, found : _, _) -> children found
        (_, _, found : _) -> children found
        _ -> nodes

-- | The nodes as Markdown, their links resolved from the URL.
markdown :: Text -> [Node] -> Text
markdown base = Text.strip . Text.intercalate "\n\n" . blocks (resolvedFrom base)

-- | What a reference on the page of the URL leads to. Parsing one takes longer than the rest of its link, and an absolute one without dots to resolve is itself.
resolvedFrom :: Text -> Text -> Text
resolvedFrom base = \reference ->
    if any (`Text.isPrefixOf` reference) ["https://", "http://"] && not ("/." `Text.isInfixOf` reference)
        then reference
        else fromMaybe reference do
            relative <- URI.parseURIReference (Text.unpack reference)
            absolute <- parsed
            pure (Text.pack (URI.uriToString id (relative `URI.relativeTo` absolute) ""))
  where
    parsed = URI.parseAbsoluteURI (Text.unpack base)

reachable :: Text -> Bool
reachable url = not (any (`Text.isPrefixOf` Text.toLower url) ["data:", "blob:"])

destination :: Text -> Text
destination = Text.replace "(" "%28" . Text.replace ")" "%29"

mediaSource :: (Text -> Text) -> Node -> Maybe Text
mediaSource resolve node = case node of
    Element "img" _ _ -> source [node]
    Element name _ inside | name `elem` ["video", "audio"] -> source (node : named "source" (descendants inside))
    _ -> Nothing
  where
    source candidates = resolve <$> listToMaybe (filter reachable (mapMaybe (attribute "src") candidates))

ignored, blockElements :: [Text]
ignored = ["head", "nav", "noscript", "svg", "template", "button", "form", "title"]
blockElements = ["p", "div", "section", "article", "aside", "header", "footer", "main", "body", "figure", "figcaption", "details", "summary", "address", "dl", "dt", "dd", "h1", "h2", "h3", "h4", "h5", "h6", "ul", "ol", "li", "pre", "table", "blockquote", "hr", "html"]

isBlock :: Node -> Bool
isBlock = \case
    Element name _ _ -> name `elem` blockElements && name `notElem` ignored
    Content _ -> False

blocks :: (Text -> Text) -> [Node] -> [Text]
blocks resolve = go []
  where
    go run [] = paragraph run
    go run (node : rest)
        | isBlock node = paragraph run <> block node <> go [] rest
        | otherwise = go (node : run) rest
    paragraph run = filter (not . Text.null) [Text.strip (squeeze (inline resolve (reverse run)))]
    block node@(Element name _ inside)
        | name `elem` ["h1", "h2", "h3", "h4", "h5", "h6"] = [Text.replicate (Char.digitToInt (Text.last name)) "#" <> " " <> oneLine (inline resolve inside)]
        | name == "ul" = [list resolve (const "- ") inside]
        | name == "ol" = [list resolve (\number -> Text.pack (show number) <> ". ") inside]
        | name == "pre" = [fence node]
        | name == "table" = [table resolve inside]
        | name == "blockquote" = [Text.intercalate "\n" (map ("> " <>) (Text.lines (Text.intercalate "\n\n" (blocks resolve inside))))]
        | name == "hr" = ["---"]
        | otherwise = blocks resolve inside
    block (Content _) = []

oneLine :: Text -> Text
oneLine = Text.unwords . Text.words

collapse :: Text -> Text
collapse = Text.concat . pieces
  where
    pieces text = case Text.break Char.isSpace text of
        (word, "") -> [word]
        (word, rest) -> word : " " : pieces (Text.dropWhile Char.isSpace rest)

squeeze :: Text -> Text
squeeze = Text.intercalate "\n" . map (Text.strip . collapse) . Text.splitOn "\n"

list :: (Text -> Text) -> (Int -> Text) -> [Node] -> Text
list resolve marker items = Text.intercalate "\n" (zipWith item [1 ..] (filter isItem items))
  where
    isItem = \case
        Element "li" _ _ -> True
        _ -> False
    item number node =
        let prefix = marker number
            body = Text.lines (Text.intercalate "\n" (blocks resolve (children node)))
         in Text.intercalate "\n" (zipWith (<>) (prefix : repeat (Text.replicate (Text.length prefix) " ")) body)

fence :: Node -> Text
fence node = "```" <> language <> "\n" <> Text.dropWhileEnd (== '\n') (textOf node) <> "\n```"
  where
    language = fromMaybe "" do
        code <- listToMaybe (named "code" (children node))
        classes <- attribute "class" code
        listToMaybe (mapMaybe (Text.stripPrefix "language-") (Text.words classes))

table :: (Text -> Text) -> [Node] -> Text
table resolve inside = case map row (named "tr" (descendants inside)) of
    [] -> ""
    header : body -> Text.intercalate "\n" (header : separator header : body)
  where
    cells = filter \case
        Element name _ _ -> name `elem` ["td", "th"]
        Content _ -> False
    row node = "| " <> Text.intercalate " | " (map cell (cells (children node))) <> " |"
    cell node = Text.replace "|" "\\|" (oneLine (inline resolve (children node)))
    separator header = "| " <> Text.intercalate " | " (replicate (Text.count " | " header + 1) "---") <> " |"

inline :: (Text -> Text) -> [Node] -> Text
inline resolve = foldMap \case
    Content text -> collapse text
    node@(Element name attributes inside)
        | name `elem` ignored -> ""
        | name `elem` ["img", "video", "audio"] -> maybe "" (\url -> "![" <> alternative attributes <> "](" <> destination url <> ")") (mediaSource resolve node)
        | name == "br" -> "\n"
        | name `elem` ["b", "strong"] -> wrapped "**" inside
        | name `elem` ["i", "em"] -> wrapped "*" inside
        | name == "code" -> wrapped "`" inside
        | name == "a" -> maybe (inline resolve inside) (anchor (inline resolve inside)) (resolve <$> lookup "href" attributes)
        | name `elem` blockElements -> " " <> inline resolve inside <> " "
        | otherwise -> inline resolve inside
      where
        wrapped mark nodes = let text = inline resolve nodes in if Text.null (Text.strip text) then text else mark <> Text.strip text <> mark
        alternative = Text.concatMap (\character -> if character `elem` ("[]\\" :: String) then Text.pack ['\\', character] else Text.singleton character) . oneLine . fromMaybe "" . lookup "alt"
        anchor text url
            | oneLine text == url = "<" <> destination url <> ">"
            | otherwise = "[" <> oneLine text <> "](" <> destination url <> ")"
