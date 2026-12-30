-- | The parts of a 'Value', for a list comprehension to ask for what one wants of it.
module Nisaba.Value (
    (!),
    each,
    every,
    textOf,
    as,
    Failure (..),
) where

import Control.Exception (Exception (..), throw)
import Data.Aeson (FromJSON, Key, Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- | Why a text can't be read, or a value isn't of the type.
newtype Failure = Failure Text

instance Show Failure where
    show (Failure why) = Text.unpack why

instance Exception Failure where
    backtraceDesired _ = False

-- | What an object has under the key, and null where there is none: @job ! "steps" ! "name"@.
(!) :: Value -> Key -> Value
value ! key = case value of
    Object object -> fromMaybe Null (KeyMap.lookup key object)
    _ -> Null

infixl 9 !

-- | What is in an array, or under the keys of an object; nothing for anything else.
each :: Value -> [Value]
each = \case
    Array array -> toList array
    Object object -> KeyMap.elems object
    _ -> []

-- | The elements of the name in what 'Nisaba.html' or 'Nisaba.xml' read, however deep.
every :: Text -> Value -> [Value]
every name value = [value | value ! "tag" == String name] <> concatMap (every name) (inside value)

-- | All the text in an element, or in anything else.
textOf :: Value -> Text
textOf = \case
    String string -> string
    value -> foldMap textOf (inside value)

-- What is in an element are its children, not its name and attributes.
inside :: Value -> [Value]
inside value = each (if value ! "tag" == Null then value else value ! "children")

-- | The value as a type of one's own, or as @Int@, @[Text]@ and the like.
as :: (FromJSON result) => Value -> result
as value = case Aeson.fromJSON value of
    Aeson.Success result -> result
    Aeson.Error why -> throw (Failure (Text.pack why))
