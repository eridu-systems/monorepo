{-# LANGUAGE Trustworthy #-}

-- | What a session tells the programs that show it: what values look like, and the messages between them. It is a package of its own, as those programs do without GHC.
module Replumb.Wire (
    -- * Code
    Code (..),
    Binding (..),

    -- * What values look like
    Display (..),
    plain,
    Entry (..),
    Kind (..),
    indicator,
    label,
    FileDiff (..),
    Hunk (..),
    Line (..),

    -- * Messages
    Request (..),
    Reply (..),
    Ending (..),
    Completions (..),
    Candidate (..),
    Description (..),
) where

import Codec.Serialise qualified as Serialise
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.List qualified as List
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics qualified as Generics

-- | Haskell code with the values interpolated in it.
data Code = Code {text :: Text, bindings :: [Binding]}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Code

instance IsString Code where
    fromString text = Code{text = Text.pack text, bindings = []}

-- | An interpolated value: the variable that the code names, the type as the receiver names it, the modules of the type, and the value's CBOR.
data Binding = Binding
    { variable :: Text
    , typeName :: Text
    -- ^ A type as the receiver names it: every constructor qualified by the module it is defined in.
    , modules :: [Text]
    , bytes :: ByteString
    }
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Binding

-- | What a client asks of its session. The numbers are the client's, one for each statement. The ways to go on are of a statement up to where the cursor is in it.
data Request = Run Int Text | Stop Int | Complete Text | Describe Text
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Request
instance Aeson.ToJSON Request
instance Aeson.FromJSON Request

data Reply = Printed Int Text | Ended Int Ending | Completed Text Completions | Described Text (Maybe Description)
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Reply

-- | What each candidate puts in the place of so many characters at the end.
data Completions = Completions {replacing :: Int, candidates :: [Candidate]}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Completions
instance Aeson.ToJSON Completions
instance Aeson.FromJSON Completions

-- | One that is a name in scope can be described, by its label.
data Candidate = Candidate {label, replacement :: Text, isName :: Bool}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Candidate
instance Aeson.ToJSON Candidate
instance Aeson.FromJSON Candidate

-- | A name's type, or its kind if it is a type, and its documentation.
data Description = Description {signature :: Text, documentation :: Maybe Text}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Description
instance Aeson.ToJSON Description
instance Aeson.FromJSON Description

-- | What a statement came to, why it failed or what it shows, and the directory that the session is in by then.
data Ending = Ending {directory :: FilePath, result :: Either Text (Maybe Display)}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Ending

-- | A statement's value, drawn by what it is: text as it is, prose (Markdown) that a host sets flush to both edges, Haskell that a host highlights, paths in a grid, rows of cells in columns (each column set as its cells are: prose flush, Haskell highlighted), the changes of files, a picture (its media type and its bytes as Base64), or several of them one after another.
data Display
    = Plain Text
    | Prose Text
    | Haskell Text
    | Grid FilePath [Entry]
    | Table [[Display]]
    | Diff [FileDiff]
    | Stack [Display]
    | Picture {mediaType :: Text, base64 :: Text}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Display
instance Aeson.ToJSON Display
instance Aeson.FromJSON Display

-- | The text of a display, as a host that has only text shows it, and as the model of an agent reads it: a grid has a path to a line with the @ls -F@ indicator of its kind, a table a row to a line with the cells two spaces apart and no space at its end, a diff the unified one.
plain :: Display -> Text
plain = \case
    Plain text -> text
    Prose text -> text
    Haskell text -> text
    Grid _ entries -> Text.intercalate "\n" (label <$> entries)
    Table rows -> Text.intercalate "\n" [Text.stripEnd (Text.intercalate "  " (Text.replace "\n" " " . plain <$> row)) | row <- rows]
    Diff changes -> Text.intercalate "\n" (concatMap cappedChange changes)
    Stack displays -> Text.intercalate "\n" (plain <$> displays)
    Picture{mediaType} -> "[picture " <> mediaType <> "]"

cappedChange :: FileDiff -> [Text]
cappedChange change = maybe [] (pure . Text.pack) change.path <> shownLines <> ["… (" <> Text.pack (show (length diffLines - 120)) <> " more lines)" | length diffLines > 120]
  where
    diffLines = concatMap (Text.lines . Text.pack . show) change.hunks
    shownLines = cut <$> take 120 diffLines
    cut line
        | Text.length line > 240 = Text.take 240 line <> "… (" <> Text.pack (show (Text.length line - 240)) <> " more characters)"
        | otherwise = line

-- | What a path is, as @ls --color@ tells apart: a symbolic link whose target is missing is an 'Orphan'.
data Kind = Directory | Symlink | Orphan | Executable | Socket | Pipe | Device | Regular
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Kind
instance Aeson.ToJSON Kind
instance Aeson.FromJSON Kind

-- | A path with its kind, and whether it is a directory or a link to one, which a host browses into.
data Entry = Entry {path :: FilePath, kind :: Kind, directory :: Bool}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise Entry
instance Aeson.ToJSON Entry
instance Aeson.FromJSON Entry

-- | The @ls -F@ indicator of a kind (@/ @ * = |@), which a regular file and a device don't have.
indicator :: Kind -> Text
indicator = \case
    Directory -> "/"
    Symlink -> "@"
    Orphan -> "@"
    Executable -> "*"
    Socket -> "="
    Pipe -> "|"
    _ -> ""

-- | The path and the indicator of its kind.
label :: Entry -> Text
label entry = Text.pack entry.path <> indicator entry.kind

-- | A line of a hunk: unchanged, removed or added.
data Line = Context Text | Removed Text | Added Text
    deriving (Eq, Generics.Generic)

instance Serialise.Serialise Line
instance Aeson.ToJSON Line
instance Aeson.FromJSON Line

-- | The line numbers are one-based; a side with no lines starts at the line before the change, as @diff -u@ shows it.
data Hunk = Hunk
    { oldStart :: Int
    , oldCount :: Int
    , newStart :: Int
    , newCount :: Int
    , lines :: [Line]
    }
    deriving (Eq, Generics.Generic)

instance Serialise.Serialise Hunk
instance Aeson.ToJSON Hunk
instance Aeson.FromJSON Hunk

-- | The hunks of one change: of the file at the path, or of no file (text compared with text); none for a file git sees as binary.
data FileDiff = FileDiff {path :: Maybe FilePath, hunks :: [Hunk]}
    deriving (Eq, Show, Generics.Generic)

instance Serialise.Serialise FileDiff
instance Aeson.ToJSON FileDiff
instance Aeson.FromJSON FileDiff

instance Show Line where
    show (Context text) = ' ' : Text.unpack text
    show (Removed text) = '-' : Text.unpack text
    show (Added text) = '+' : Text.unpack text

instance Show Hunk where
    show hunk = List.intercalate "\n" (header : fmap show hunk.lines)
      where
        header = "@@ -" <> range hunk.oldStart hunk.oldCount <> " +" <> range hunk.newStart hunk.newCount <> " @@"
        range start count = show start <> "," <> show count
    showList shown = showString (List.intercalate "\n" (fmap show shown))
