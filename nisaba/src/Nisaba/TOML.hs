-- | TOML 1.1 as a value.
module Nisaba.TOML (parse) where

import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (bimap)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Toml qualified

-- | Dates and times are strings, and so are infinities. A number that is none is null.
parse :: Text -> Either Text Value
parse = bimap Text.pack table . Toml.parse

table :: Toml.Table' position -> Value
table (Toml.MkTable entries) = Aeson.Object (KeyMap.fromMap (Map.mapKeysMonotonic Key.fromText (fmap (value . snd) entries)))

value :: Toml.Value' position -> Value
value = \case
    Toml.Integer' _ number -> Aeson.toJSON number
    Toml.Double' _ number -> Aeson.toJSON number
    Toml.List' _ elements -> Aeson.toJSON (map value elements)
    Toml.Table' _ inner -> table inner
    Toml.Bool' _ bool -> Aeson.Bool bool
    Toml.Text' _ text -> Aeson.String text
    Toml.TimeOfDay' _ time -> Aeson.toJSON time
    Toml.ZonedTime' _ time -> Aeson.toJSON time
    Toml.LocalTime' _ time -> Aeson.toJSON time
    Toml.Day' _ day -> Aeson.toJSON day
