{-# LANGUAGE Trustworthy #-}

-- | What a statement's value looks like to whoever reads it. 'ToDisplay' says it by type, and a host draws the 'Display' with whatever it has (hekhal sets prose flush to both edges, aligns tables, colours paths as @ls@ does), or reads 'plain' where it has only text. A type that is shown by its 'Show' instance says so with @deriving ToDisplay via AsShow Thing@; a value whose type has no instance at all is shown by 'Show' if it has one, and as its type otherwise.
module Replumb.Display (
    Display (..),
    ToDisplay (..),
    AsShow (..),
    plain,
    picture,
    stacked,
    timestamp,
    timestampIn,
    localTime,
) where

import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text qualified as Aeson.Text
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.Lazy qualified as Text.Lazy
import Data.Time qualified as Time
import Dub.Picture qualified as Picture
import Replumb.Code (Code (..))
import Replumb.Complete (Path (..))
import Replumb.Diff (FileDiff (..), Hunk)
import Replumb.Entry (entryOf, ordered)
import Replumb.Generation (Generation (..))
import Replumb.Haskell (Expression (..), Name (..), TypeExpression (..))
import Replumb.Internal.Session qualified as Session
import Replumb.Internal.Shown (readable)
import Replumb.Text (AsText (..), Markdown (..), ToText (..))
import Replumb.Wire (Display (..), plain)
import System.IO.Unsafe qualified as Unsafe

-- | Values that a statement can show. It runs in IO, in the statement's directory, for a value that has to look at the world to be drawn (paths and their kinds).
class ToDisplay value where
    toDisplay :: value -> IO Display

-- | A value that is shown by its 'Show' instance, a line for each field where it is long, and strings without escapes.
newtype AsShow value = AsShow value

instance (Show value) => ToDisplay (AsShow value) where
    toDisplay (AsShow value) = pure (Plain (readable (show value)))

instance ToDisplay Display where
    toDisplay = pure

instance ToDisplay Text where
    toDisplay = pure . Plain

instance ToDisplay [Char] where
    toDisplay = pure . Plain . Text.pack

-- | Prose, which a host sets flush to both edges.
instance ToDisplay Markdown where
    toDisplay (Markdown text) = pure (Prose text)

deriving via AsShow Int instance ToDisplay Int

deriving via AsShow Integer instance ToDisplay Integer

deriving via AsShow Double instance ToDisplay Double

deriving via AsShow Bool instance ToDisplay Bool

deriving via AsShow Char instance ToDisplay Char

-- | Of nothing: no text.
instance ToDisplay () where
    toDisplay () = pure (Plain "")

-- | The elements one after another.
instance {-# OVERLAPPABLE #-} (ToDisplay value) => ToDisplay [value] where
    toDisplay = stacked

-- | The value, or @Nothing@.
instance (ToDisplay value) => ToDisplay (Maybe value) where
    toDisplay = maybe (pure (Plain "Nothing")) toDisplay

-- | Whichever side it is, as it is shown.
instance (ToDisplay left, ToDisplay right) => ToDisplay (Either left right) where
    toDisplay = either toDisplay toDisplay

-- | The parts one after another.
instance (ToDisplay first, ToDisplay second) => ToDisplay (first, second) where
    toDisplay (first, second) = Stack <$> sequence [toDisplay first, toDisplay second]

instance (ToDisplay first, ToDisplay second, ToDisplay third) => ToDisplay (first, second, third) where
    toDisplay (first, second, third) = Stack <$> sequence [toDisplay first, toDisplay second, toDisplay third]

instance (ToDisplay first, ToDisplay second, ToDisplay third, ToDisplay fourth) => ToDisplay (first, second, third, fourth) where
    toDisplay (first, second, third, fourth) = Stack <$> sequence [toDisplay first, toDisplay second, toDisplay third, toDisplay fourth]

instance (ToDisplay first, ToDisplay second, ToDisplay third, ToDisplay fourth, ToDisplay fifth) => ToDisplay (first, second, third, fourth, fifth) where
    toDisplay (first, second, third, fourth, fifth) = Stack <$> sequence [toDisplay first, toDisplay second, toDisplay third, toDisplay fourth, toDisplay fifth]

-- | A table, a row for each key and its value, or each value below its key where one has several lines.
instance {-# OVERLAPPABLE #-} (ToDisplay key, ToDisplay value) => ToDisplay (Map key value) where
    toDisplay entries = do
        rows <- traverse (\(key, value) -> sequence [toDisplay key, toDisplay value]) (Map.toList entries)
        pure (if any (any (Text.any (== '\n') . plain)) rows then Stack (concat rows) else Table rows)

-- | The elements one after another.
instance (ToDisplay value) => ToDisplay (Set value) where
    toDisplay = toDisplay . Set.toList

-- | A grid of the paths, each with its kind as it is in the statement's directory, which relative paths are relative to, in the order 'ordered' gives.
instance ToDisplay [Path] where
    toDisplay paths = Grid <$> Session.workingDirectory <*> (ordered <$> traverse (\(Path path) -> entryOf path) paths)

-- | The hunks as a diff.
instance ToDisplay [Hunk] where
    toDisplay hunks = pure (Diff [FileDiff Nothing hunks])

-- | The changes as a diff, a section for each file.
instance ToDisplay [FileDiff] where
    toDisplay = pure . Diff

-- | A value that is shown as its 'ToText' text: @deriving ToDisplay via AsText Thing@.
instance (ToText value) => ToDisplay (AsText value) where
    toDisplay (AsText value) = pure (Plain (toText value))

-- | The name as written.
instance ToDisplay Name where
    toDisplay name = pure (Plain name.text)

-- | The expression, as Haskell.
instance ToDisplay Expression where
    toDisplay (Expression code) = pure (Haskell code.text)

-- | The type, as Haskell.
instance ToDisplay TypeExpression where
    toDisplay (TypeExpression text) = pure (Haskell text)

-- | JSON: on one line where it is short, and else with a line for each member.
instance ToDisplay Value where
    toDisplay = pure . Plain . laidOut 0
      where
        laidOut depth value = case value of
            Array elements | isLong value, not (null elements) -> block depth "[" "]" [laidOut (depth + 1) element | element <- foldr (:) [] elements]
            Object fields | isLong value, not (KeyMap.null fields) -> block depth "{" "}" [encoded (Key.toText key) <> ": " <> laidOut (depth + 1) field | (key, field) <- KeyMap.toAscList fields]
            _ -> encoded value
        block :: Int -> Text -> Text -> [Text] -> Text
        block depth open close members = open <> "\n" <> Text.intercalate ",\n" (map (Text.replicate (depth + 1) "  " <>) members) <> "\n" <> Text.replicate depth "  " <> close
        isLong value = Text.Lazy.compareLength (Aeson.Text.encodeToLazyText value) 100 == GT
        encoded :: (Aeson.ToJSON value) => value -> Text
        encoded = Text.Lazy.toStrict . Aeson.Text.encodeToLazyText

-- | The generation's directory.
instance ToDisplay Generation where
    toDisplay generation = pure (Plain (Text.pack generation.directory))

-- | A table, a row for each value: when it was written (see 'timestamp'), then the value as it is shown.
instance (ToDisplay value) => ToDisplay [(Time.UTCTime, value)] where
    toDisplay = fmap Table . traverse (\(time, value) -> (\shown -> [Plain (timestamp time), shown]) <$> toDisplay value)

-- | The values one after another, each as it is shown, for a list that is one block.
stacked :: (ToDisplay value) => [value] -> IO Display
stacked = fmap Stack . lazily
  where
    -- a list may have no end, or take long to make
    lazily = \case
        [] -> pure []
        value : values -> (:) <$> toDisplay value <*> Unsafe.unsafeInterleaveIO (lazily values)

-- | An instant as a header shows it, in the process's time zone (@TZ@, else the system's) with the zone's name: @2026-11-26 13:00:55 UTC@.
timestamp :: Time.UTCTime -> Text
timestamp time = timestampIn (offsetAt time) time

-- | 'timestamp' in a given zone.
timestampIn :: Time.TimeZone -> Time.UTCTime -> Text
timestampIn zone = Text.pack . Time.formatTime Time.defaultTimeLocale "%Y-%m-%d %H:%M:%S %Z" . Time.utcToZonedTime zone

-- | An instant by the clock on the wall, in the process's time zone.
localTime :: Time.UTCTime -> Time.LocalTime
localTime time = Time.utcToLocalTime (offsetAt time) time

-- | The offset of the process's time zone at an instant, which differs between summer and winter. It is pure because the zone is fixed for the life of the process.
offsetAt :: Time.UTCTime -> Time.TimeZone
offsetAt = Unsafe.unsafeDupablePerformIO . Time.getTimeZone

-- | The bytes as a picture, if they are a PNG, JPEG, GIF or WebP file. The host makes it small enough for whom it shows it to.
picture :: ByteString -> Maybe Display
picture bytes = (\header -> Picture{mediaType = header.mediaType, base64 = Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64 bytes)}) <$> Picture.headerOf bytes
