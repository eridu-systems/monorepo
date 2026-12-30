-- | The statement that makes a directory the working one, which every display of paths asks for when a directory is chosen.
module Hekhal.Path (
    cdStatement,
) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | The statement that makes the directory the working one, with the directory as the string literal that `cd` takes as the pattern it names: a character that a pattern would take for its own is quoted.
cdStatement :: FilePath -> Text
cdStatement directory = "(cd " <> Text.pack (show (quoted directory)) <> ")"
  where
    quoted = \case
        '~' : rest -> '\\' : '~' : escaped rest
        path -> escaped path
    escaped = concatMap \character -> if character `elem` ("\\*?[" :: String) then ['\\', character] else [character]
