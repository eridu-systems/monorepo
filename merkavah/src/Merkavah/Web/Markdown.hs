-- | Pieces of Markdown.
module Merkavah.Web.Markdown (
    link,
    embed,
    quoted,
) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | A link with the text to the URL.
link :: Text -> Text -> Text
link text url = "[" <> label text <> "](" <> url <> ")"

-- | The image, or another medium, at the URL with its description.
embed :: Text -> Text -> Text
embed description url = "!" <> link description url

-- | The text in one line that can stand in a link's brackets.
label :: Text -> Text
label = Text.unwords . Text.words . Text.filter (`notElem` ['[', ']'])

quoted :: Text -> Text
quoted = Text.intercalate "\n" . map (\line -> if Text.null line then ">" else "> " <> line) . Text.lines
