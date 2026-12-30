-- | Parsers that say where they failed in one line.
module Nisaba.Internal.Parse (Parser, run) where

import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Parsec qualified as Parsec
import Text.Parsec.Error qualified as Error

type Parser = Parsec.Parsec Text ()

-- | What the parser makes of the whole text.
run :: Parser value -> Text -> Either Text value
run parser text = either (Left . described) Right (Parsec.parse (parser <* Parsec.eof) "" text)

described :: Parsec.ParseError -> Text
described failure = "line " <> shown Parsec.sourceLine <> ", column " <> shown Parsec.sourceColumn <> ": " <> Text.intercalate ", " (List.filter (not . Text.null) (Text.lines messages))
  where
    shown part = Text.pack (show (part (Parsec.errorPos failure)))
    messages = Text.pack (Error.showErrorMessages "or" "unknown error" "expecting" "unexpected" "end of input" (Error.errorMessages failure))
