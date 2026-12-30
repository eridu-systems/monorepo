-- | XML as a tree. Names keep their prefixes (@dc:title@), and of a document type nothing is read, so its entities are unknown.
module Nisaba.XML (parse) where

import Control.Applicative (many, some, (<|>))
import Control.Monad qualified as Monad
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Nisaba.Internal.Parse (Parser)
import Nisaba.Internal.Parse qualified as Parse
import Nisaba.Node (Node (..))
import Text.Parsec (char, choice, lookAhead, manyTill, noneOf, notFollowedBy, satisfy, skipMany, spaces, string, try, unexpected, (<?>))
import Text.Parsec qualified as Parsec

-- | The document's root element.
parse :: Text -> Either Text Node
parse = Parse.run (around *> element <* around) . Text.replace "\r\n" "\n"
  where
    around = skipMany (Monad.void Parsec.space <|> aside <|> documentType)

-- | A comment or a processing instruction.
aside :: Parser ()
aside = enclosed "<!--" "-->" <|> enclosed "<?" "?>"
  where
    enclosed open close = Monad.void (between open close)

documentType :: Parser ()
documentType = try (string "<!DOCTYPE") *> inside
  where
    inside = skipMany (Monad.void (noneOf "<>\"'") <|> literal <|> aside <|> (char '<' *> inside)) <* char '>'
    literal = choice [char quote *> skipMany (satisfy (/= quote)) <* char quote | quote <- ['"', '\'']]

between :: String -> String -> Parser Text
between open close = Text.pack <$> (try (string open) *> manyTill Parsec.anyChar (try (string close)))

element :: Parser Node
element = do
    tag <- try (char '<' *> name)
    attributes <- many (try (some Parsec.space *> lookAhead (satisfy startsName)) *> attributeIn)
    ending <- spaces *> (string "/>" <|> string ">")
    case map fst attributes List.\\ List.nub (map fst attributes) of
        repeated : _ -> fail ("two attributes named " <> Text.unpack repeated)
        [] -> pure ()
    Element tag attributes <$> if ending == "/>" then pure [] else content <* closing tag
  where
    attributeIn = (,) <$> name <* spaces <* char '=' <* spaces <*> (Text.map unbroken . Text.concat <$> quoted)
    unbroken character = if Char.isSpace character then ' ' else character
    quoted = choice [char quote *> many (chunk ['<', '&', quote] <|> reference) <* char quote | quote <- ['"', '\'']] <?> "a quoted value"
    closing tag = do
        closed <- string "</" *> name <* spaces
        Monad.when (closed /= tag) (unexpected ("</" <> Text.unpack closed <> "> in <" <> Text.unpack tag <> ">"))
        char '>'

content :: Parser [Node]
content = joined <$> many (Content <$> (chunk ['<', '&'] <|> reference <|> between "<![CDATA[" "]]>") <|> Content "" <$ aside <|> (try (notFollowedBy (string "</")) *> element))
  where
    joined nodes = case List.span isContent nodes of
        ([], []) -> []
        ([], node : rest) -> node : joined rest
        (texts, rest) -> [Content text | let { text = Text.concat [piece | Content piece <- texts] }, not (Text.null text)] <> joined rest
    isContent = \case
        Content _ -> True
        Element{} -> False

chunk :: [Char] -> Parser Text
chunk ends = Text.pack <$> some (satisfy (`notElem` ends))

reference :: Parser Text
reference = do
    entity <- Text.pack <$> (char '&' *> manyTill (satisfy (\character -> Char.isAlphaNum character || character `elem` ("#_.-:" :: String))) (char ';'))
    maybe (fail ("unknown entity &" <> Text.unpack entity <> ";")) pure (Map.lookup entity predefined <|> (Text.stripPrefix "#" entity >>= numbered))
  where
    predefined = Map.fromList [("amp", "&"), ("lt", "<"), ("gt", ">"), ("quot", "\""), ("apos", "'")]
    numbered digits = do
        let (base, isDigit, written) = maybe (10, Char.isDigit, digits) (16,Char.isHexDigit,) (Text.stripPrefix "x" digits)
        Monad.guard (not (Text.null written) && Text.all isDigit written)
        let code = Text.foldl' (\total digit -> min 0x110000 (total * base + Char.digitToInt digit)) 0 written
        Monad.guard (code < 0x110000)
        pure (Text.singleton (Char.chr code))

name :: Parser Text
name = Text.pack <$> ((:) <$> satisfy startsName <*> many (satisfy continues)) <?> "a name"
  where
    continues character = startsName character || Char.isAlphaNum character || character `elem` ("-." :: String)

startsName :: Char -> Bool
startsName character = Char.isAlpha character || character == '_' || character == ':'
