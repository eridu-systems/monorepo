{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE TypeFamilies #-}

-- | What a REPL's statements have of the Prelude. It is the standard one, with 'Text' in scope, and what gives or takes a 'String' there does so here with 'Text' as well: a function takes either, and gives whichever its place wants, 'Text' where nothing says. What reads and writes runs in the host's monad as well as in IO, so that it mixes with its actions in one @do@. The functions for writing 'Show' and 'Read' instances are the Prelude's.
module Replumb.Prelude (
    module Prelude,
    Text,
    putStr,
    putStrLn,
    print,
    getLine,
    getContents,
    interact,
    readFile,
    writeFile,
    appendFile,
    show,
    read,
    reads,
    readIO,
    readLn,
    error,
    errorWithoutStackTrace,
    fail,
    userError,
    Sized (..),
    Sequence (..),
    all,
    notElem,
    (++),
    concat,
    concatMap,
) where

import Control.Monad.IO.Class (MonadIO (..))
import Data.Bifunctor (second)
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Data.Text.Encoding.Error qualified as Encoding
import Data.Text.IO qualified as Text.IO
import GHC.Stack (HasCallStack)
import Replumb.Internal.Directory qualified as Directory
import Replumb.Internal.Home (expandHome)
import Replumb.Text (ToText (..))
import Prelude hiding (all, any, appendFile, break, concat, concatMap, drop, dropWhile, elem, error, errorWithoutStackTrace, fail, filter, getContents, getLine, interact, length, lines, notElem, null, print, putStr, putStrLn, read, readFile, readIO, readLn, reads, reverse, show, span, splitAt, take, takeWhile, unlines, unwords, userError, words, writeFile, (++))
import Prelude qualified

-- | Writes the text, or whatever 'ToText' renders, to the standard output.
putStr :: (MonadIO m, ToText value) => value -> m ()
putStr = liftIO . Text.IO.putStr . toText

-- | Writes the text, or whatever 'ToText' renders, and a newline to the standard output.
putStrLn :: (MonadIO m, ToText value) => value -> m ()
putStrLn = liftIO . Text.IO.putStrLn . toText

-- | Writes the 'show' of the value and a newline to the standard output.
print :: (MonadIO m, Show value) => value -> m ()
print = liftIO . Prelude.print

-- | A line of the standard input, without its newline.
getLine :: (MonadIO m, IsString text) => m text
getLine = liftIO (fromText <$> Text.IO.getLine)

-- | The rest of the standard input.
getContents :: (MonadIO m, IsString text) => m text
getContents = liftIO (fromText <$> Text.IO.getContents)

-- | Writes what the function makes of the standard input to the standard output.
interact :: (MonadIO m, IsString input, ToText output) => (input -> output) -> m ()
interact function = getContents >>= putStr . function

-- | What the file says, read as UTF-8. The path may start with @~@, and is relative to the directory that @cd@ sets.
readFile :: (MonadIO m, ToText path, IsString text) => path -> m text
readFile path = liftIO (fromText . Encoding.decodeUtf8With Encoding.lenientDecode <$> (pathOf path >>= Directory.readFile))

-- | Makes the text all that the file, whose path is as for 'readFile', says.
writeFile :: (MonadIO m, ToText path, ToText text) => path -> text -> m ()
writeFile path text = liftIO (pathOf path >>= (`Directory.writeFile` Encoding.encodeUtf8 (toText text)))

-- | Adds the text to the end of the file, whose path is as for 'readFile'.
appendFile :: (MonadIO m, ToText path, ToText text) => path -> text -> m ()
appendFile path text = liftIO (pathOf path >>= (`Directory.appendFile` Encoding.encodeUtf8 (toText text)))

pathOf :: (ToText path) => path -> IO FilePath
pathOf = expandHome . unpacked

unpacked :: (ToText text) => text -> String
unpacked = Text.unpack . toText

fromText :: (IsString text) => Text -> text
fromText = fromString . Text.unpack

-- | The value as Haskell writes it.
show :: (Show value, IsString text) => value -> text
show = fromString . Prelude.show

-- | The value that the text writes, which it must be one of.
read :: (HasCallStack, Read value, ToText text) => text -> value
read = Prelude.read . unpacked

-- | The values that the text starts with, each with the rest of the text.
reads :: (Read value, ToText text, IsString rest) => text -> [(value, rest)]
reads = map (second fromString) . Prelude.reads . unpacked

-- | As 'read', but throws as it runs.
readIO :: (MonadIO m, Read value, ToText text) => text -> m value
readIO = liftIO . Prelude.readIO . unpacked

-- | The value that a line of the standard input writes.
readLn :: (MonadIO m, Read value) => m value
readLn = liftIO Prelude.readLn

-- | Stops with the message.
error :: (HasCallStack, ToText message) => message -> value
error = Prelude.error . unpacked

-- | Stops with the message, and doesn't say where.
errorWithoutStackTrace :: (ToText message) => message -> value
errorWithoutStackTrace = Prelude.errorWithoutStackTrace . unpacked

-- | Fails with the message, as the monad does.
fail :: (MonadFail m, ToText message) => message -> m value
fail = Prelude.fail . unpacked

-- | An exception that says the message.
userError :: (ToText message) => message -> IOError
userError = Prelude.userError . unpacked

-- | What 'length', 'null', 'any' and 'elem' look through: a 'Text', or anything 'Foldable', as the Prelude's do.
class Sized s where
    -- | What it is made of: 'Char' for 'Text' and for 'String'.
    type ElementOf s

    -- | The number of characters, or of elements.
    length :: s -> Int

    -- | Whether there are none.
    null :: s -> Bool

    -- | Whether one satisfies the predicate.
    any :: (ElementOf s -> Bool) -> s -> Bool

    -- | Whether it is one of them.
    elem :: (Eq (ElementOf s)) => ElementOf s -> s -> Bool

instance Sized Text where
    type ElementOf Text = Char
    length = Text.length
    null = Text.null
    any = Text.any
    elem = Text.elem

instance (Foldable t) => Sized (t a) where
    type ElementOf (t a) = a
    length = Prelude.length
    null = Prelude.null
    any = Prelude.any
    elem = Prelude.elem

infix 4 `elem`, `notElem`

-- | Whether every one satisfies the predicate.
all :: (Sized s) => (ElementOf s -> Bool) -> s -> Bool
all predicate = not . any (not . predicate)

-- | Whether it is none of them.
notElem :: (Sized s, Eq (ElementOf s)) => ElementOf s -> s -> Bool
notElem element = not . elem element

-- | The list functions of the Prelude, and the ones of "Data.List" that command output needs, on 'Text' as well as on lists. The text functions that split into lines and words are for text only: a list of anything else fails to type.
class (Monoid s, Sized s) => Sequence s where
    -- | The first characters, or elements.
    take :: Int -> s -> s

    -- | All but the first characters, or elements.
    drop :: Int -> s -> s

    -- | 'take' and 'drop' together.
    splitAt :: Int -> s -> (s, s)

    -- | The sequence backwards.
    reverse :: s -> s

    -- | What satisfies the predicate.
    filter :: (ElementOf s -> Bool) -> s -> s

    -- | The longest prefix that satisfies the predicate.
    takeWhile :: (ElementOf s -> Bool) -> s -> s

    -- | What is left after the longest prefix that satisfies the predicate.
    dropWhile :: (ElementOf s -> Bool) -> s -> s

    -- | 'takeWhile' and 'dropWhile' together.
    span :: (ElementOf s -> Bool) -> s -> (s, s)

    -- | 'span' of the negated predicate.
    break :: (ElementOf s -> Bool) -> s -> (s, s)

    -- | Whether the first is the beginning of the second.
    isPrefixOf :: (Eq (ElementOf s)) => s -> s -> Bool

    -- | Whether the first is the end of the second.
    isSuffixOf :: (Eq (ElementOf s)) => s -> s -> Bool

    -- | Whether the first is somewhere in the second.
    isInfixOf :: (Eq (ElementOf s)) => s -> s -> Bool

    -- | The lines of the text, without their newlines.
    lines :: (ElementOf s ~ Char) => s -> [s]

    -- | The lines, each followed by a newline.
    unlines :: (ElementOf s ~ Char) => [s] -> s

    -- | The words of the text, which spaces separate.
    words :: (ElementOf s ~ Char) => s -> [s]

    -- | The words, with a space between each.
    unwords :: (ElementOf s ~ Char) => [s] -> s

instance Sequence Text where
    take = Text.take
    drop = Text.drop
    splitAt = Text.splitAt
    reverse = Text.reverse
    filter = Text.filter
    takeWhile = Text.takeWhile
    dropWhile = Text.dropWhile
    span = Text.span
    break = Text.break
    isPrefixOf = Text.isPrefixOf
    isSuffixOf = Text.isSuffixOf
    isInfixOf = Text.isInfixOf
    lines = Text.lines
    unlines = Text.unlines
    words = Text.words
    unwords = Text.unwords

instance Sequence [a] where
    take = Prelude.take
    drop = Prelude.drop
    splitAt = Prelude.splitAt
    reverse = Prelude.reverse
    filter = Prelude.filter
    takeWhile = Prelude.takeWhile
    dropWhile = Prelude.dropWhile
    span = Prelude.span
    break = Prelude.break
    isPrefixOf = List.isPrefixOf
    isSuffixOf = List.isSuffixOf
    isInfixOf = List.isInfixOf
    lines = Prelude.lines
    unlines = Prelude.unlines
    words = Prelude.words
    unwords = Prelude.unwords

-- | The sequences of anything 'Foldable', one after another.
concat :: (Foldable t, Sequence s) => t s -> s
concat = Foldable.fold

-- | The sequences that the function makes of anything 'Foldable', one after another.
concatMap :: (Foldable t, Sequence s) => (a -> s) -> t a -> s
concatMap = foldMap

infixr 5 ++

-- | One sequence after another.
(++) :: (Sequence s) => s -> s -> s
(++) = (<>)
