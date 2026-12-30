{-# LANGUAGE Trustworthy #-}

-- | How values become text and come back from it. 'ToText' renders a value, which @#{expression}@ in @[text|…|]@ uses; 'FromText' reads one from text that came from outside, and says why it can't. A type that has both is shown, written in code and encoded in JSON as its text through 'AsText':
--
-- > deriving (Show, IsString, ToJSON, FromJSON) via AsText Thing
--
-- Quotations need no import: the REPL and the build of an RC module expand them.
--
-- @[text|…|]@ is text written as it is: line breaks, blank lines and characters beyond ASCII need no escapes, and the indentation that a block shares is dropped when the block starts on its own line. A closing bracket on a line of its own ends the text with a line break, as a file or a spliced block needs; one right after the last word doesn't. Where a string literal is wanted (a message, a rich text, a file's contents) a quotation is one. Two sequences are special: @##{@ is a literal @#{@ that opens no interpolation, and @|\]@ is a @|]@ that doesn't end the quotation.
--
-- @[raw|…|]@ is text with nothing special in it but the end of the quotation: no interpolation, no dedent and no dropped first or last line break, so what stands between the brackets is the text, a trailing newline included. A bar followed by a closing bracket is written @|\]@, as in @[text|…|]@. Use it for text that has @#{@ in it, and for the text of an @edit@ or @write@ that must keep its line breaks; where a command is wanted (@capture [raw|…|]@) it is a script, without the interpolation checks of @[sh|…|]@. An interpolation that is wrong in @[text|…|]@ or @[sh|…|]@ is reported at its own @#{@, inside the quotation.
--
-- > send parent [text|done — tests pass
-- >
-- > two paragraphs are fine|]
module Replumb.Text (
    ToText (..),
    FromText (..),
    AsText (..),
    Markdown (..),
    maybeFromText,
) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.String (IsString (..))
import Data.Text qualified as Text
import Dub.Markdown (Markdown (..))

-- | What @#{expression}@ puts into the text.
class ToText value where
    toText :: value -> Text.Text

-- | Values that text from outside can be: the value, or the reason the text isn't one.
class FromText value where
    fromText :: Text.Text -> Either Text.Text value

instance ToText Text.Text where
    toText = id

instance FromText Text.Text where
    fromText = Right

instance ToText Char where
    toText = Text.singleton

instance (a ~ Char) => ToText [a] where
    toText = Text.pack

instance ToText Int where
    toText = Text.pack . show

instance ToText Integer where
    toText = Text.pack . show

-- | Of nothing: no text.
instance ToText () where
    toText () = ""

instance ToText Markdown where
    toText (Markdown text) = text

-- | A value that is shown, written in code and encoded in JSON as the string of its text.
newtype AsText value = AsText value

-- | As the string literal that 'fromString' reads back.
instance (ToText value) => Show (AsText value) where
    showsPrec precedence (AsText value) = showsPrec precedence (Text.unpack (toText value))

-- | Throws the reason the text isn't a value.
instance (FromText value) => IsString (AsText value) where
    fromString = either (error . Text.unpack) AsText . fromText . Text.pack

-- | The value of the text, if it is one.
maybeFromText :: (FromText value) => Text.Text -> Maybe value
maybeFromText = either (const Nothing) Just . fromText

instance (ToText value) => Aeson.ToJSON (AsText value) where
    toJSON (AsText value) = Aeson.toJSON (toText value)

instance (FromText value) => Aeson.FromJSON (AsText value) where
    parseJSON = Aeson.withText "text" parsed

instance (ToText value) => Aeson.ToJSONKey (AsText value) where
    toJSONKey = Aeson.Types.toJSONKeyText \(AsText value) -> toText value

instance (FromText value) => Aeson.FromJSONKey (AsText value) where
    fromJSONKey = Aeson.FromJSONKeyTextParser parsed

parsed :: (FromText value) => Text.Text -> Aeson.Types.Parser (AsText value)
parsed = either (fail . Text.unpack) (pure . AsText) . fromText
