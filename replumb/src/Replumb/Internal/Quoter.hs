-- | The names that open a quotation, which "Replumb.Internal.Quotation" expands. None is a name in scope, so what looks one up as a name is told what it is.
module Replumb.Internal.Quoter (Quoter (..), quoterName, quoterNamed, explanation) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)

data Quoter = QuoteText | QuoteSh | QuoteShAttached | QuoteHs | QuoteHsType | QuoteRaw
    deriving (Bounded, Enum)

quoterName :: Quoter -> Text
quoterName = \case
    QuoteText -> "text"
    QuoteSh -> "sh"
    QuoteShAttached -> "sh'"
    QuoteHs -> "hs"
    QuoteHsType -> "hsType"
    QuoteRaw -> "raw"

quoterNamed :: Text -> Maybe Quoter
quoterNamed = (`Map.lookup` Map.fromList [(quoterName quoter, quoter) | quoter <- [minBound ..]])

-- | What the quotation is, as a phrase that follows its name.
explanation :: Quoter -> Text
explanation quoter = "a quotation, written [" <> quoterName quoter <> "|…|] without an import: " <> gives
  where
    gives = case quoter of
        QuoteText -> "text with #{expression} interpolated"
        QuoteSh -> "a shell command, each #{expression} in it one quoted word"
        QuoteShAttached -> "a shell command run on the terminal"
        QuoteHs -> "Haskell code, each #{expression} in it a value"
        QuoteHsType -> "a type expression"
        QuoteRaw -> "text as it stands, nothing interpolated"
