-- | Structured text in a REPL: each format as aeson's 'Value', and its parts ("Nisaba.Value"), and objects to write ("Nisaba.Object").
--
-- > [item ! "name" | item <- each (yaml file ! "items")]
-- > [row ! "id" | row <- each (csv file), row ! "status" == "failed"]
-- > [link ! "attributes" ! "href" | link <- every "a" (html page)]
-- > valueOf [#name "bolt", #sizes [3, 5]]
--
-- What isn't there is null, so a misspelt key is too. What can't be read is thrown; the modules below give it as a 'Left'.
module Nisaba (
    json,
    jsonLines,
    yaml,
    toml,
    csv,
    tsv,
    xml,
    html,
    (!),
    each,
    every,
    textOf,
    as,
    Value (..),
    Field (..),
    JSON (..),
    Failure (..),
) where

import Control.Exception (throw)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Bifunctor (bimap, first)
import Data.Char qualified as Char
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Nisaba.CSV qualified as CSV
import Nisaba.HTML qualified as HTML
import Nisaba.Node qualified as Node
import Nisaba.Object
import Nisaba.TOML qualified as TOML
import Nisaba.Value
import Nisaba.XML qualified as XML
import Nisaba.YAML qualified as YAML

json :: Text -> Value
json = reading "JSON" (first Text.pack . Aeson.eitherDecodeStrictText)

-- | A value on each line, as an array.
jsonLines :: Text -> Value
jsonLines = reading "JSON" (fmap Aeson.toJSON . traverse line . filter (Text.any (not . Char.isSpace) . snd) . zip [1 :: Int ..] . Text.lines)
  where
    line (number, text) = bimap (\why -> "line " <> Text.pack (show number) <> ": " <> Text.pack why) (id @Value) (Aeson.eitherDecodeStrictText text)

-- | A file of several documents is an array of them. By YAML 1.2, @no@ and @on@ are strings.
yaml :: Text -> Value
yaml = reading "YAML" YAML.parse

-- | Dates and times are strings.
toml :: Text -> Value
toml = reading "TOML" TOML.parse

-- | An array of an object for each row, named by the first row. Every cell is a string.
csv :: Text -> Value
csv = reading "CSV" (CSV.parse ',')

-- | 'csv' with tabs.
tsv :: Text -> Value
tsv = reading "TSV" (CSV.parse '\t')

-- | The root element. Each is @{"tag", "attributes", "children"}@, with text as strings among the children.
xml :: Text -> Value
xml = reading "XML" (fmap Node.toValue . XML.parse)

-- | The page's nodes, elements as in 'xml', names in small letters, without scripts and styles. Any text is HTML.
html :: Text -> Value
html = Aeson.toJSON . map Node.toValue . HTML.parse . withoutMark

reading :: Text -> (Text -> Either Text Value) -> Text -> Value
reading format parse = either (throw . Failure . ((format <> ": ") <>)) id . parse . withoutMark

-- | Without the byte order mark that some programs start a file with.
withoutMark :: Text -> Text
withoutMark text = fromMaybe text (Text.stripPrefix "\xfeff" text)
