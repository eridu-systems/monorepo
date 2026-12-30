{-# LANGUAGE Trustworthy #-}

-- | What a search finds, as it is found: where, and what is there. A list of matches is best first.
module Replumb.Match (
    Match (..),
    Position (..),
) where

import Codec.Serialise qualified as Serialise
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics qualified as Generics
import Replumb.Complete (Path (..))
import Replumb.Display (Display (..), ToDisplay (..))
import Replumb.Haskell (Name (..), TypeExpression (..))

-- | A place and what it holds: a name and its type, a line of a file and its text, a URL and a page's snippet.
data Match location body = Match {location :: location, body :: body}
    deriving (Eq, Show, Generics.Generic)

instance (Serialise.Serialise location, Serialise.Serialise body) => Serialise.Serialise (Match location body)

-- | A line of a file: the column is the byte offset of the match in the line, from one.
data Position = Position {path :: Path, line :: Int, column :: Int}
    deriving (Eq, Show)

-- | A table, a row for each name: the name, qualified by the module that exports it, and its type.
instance ToDisplay [Match Name TypeExpression] where
    toDisplay matches = pure (Table [[Plain name, Plain type_] | Match{location = Name _ name, body = TypeExpression type_} <- matches])

instance ToDisplay (Match Name TypeExpression) where
    toDisplay match = toDisplay [match]

-- | The path of each file, and under it a table, a row for each line: its number, and the line.
instance ToDisplay [Match Position Text] where
    toDisplay matches = pure (Stack (concatMap file (NonEmpty.groupBy (\one other -> one.location.path == other.location.path) matches)))
      where
        file found@(Match{location = Position{path = Path path}} :| _) = [Plain (Text.pack path), Table [[Plain (Text.pack (show match.location.line)), Plain match.body] | match <- NonEmpty.toList found]]

instance ToDisplay (Match Position Text) where
    toDisplay match = toDisplay [match]
