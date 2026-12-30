{-# LANGUAGE NoOverloadedStrings #-}

-- | Haskell source as lines of tokens, for highlighting text that is still being typed. Each token has what it is, nothing is parsed, a string or a comment that has no end goes on to the end of the text, and every character of the text is in some token.
module Hekhal.Internal.Highlight (
    Syntax (..),
    Token (..),
    highlight,
) where

import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isHexDigit, isPunctuation, isSpace, isSymbol)
import Data.Text (Text)
import Data.Text qualified as Text

-- | What a token is, when it is anything that is told apart.
data Syntax = Keyword | StringLiteral | NumberLiteral | Comment | Operator
    deriving (Eq, Show)

-- | A run of characters in one line, and what they are: nothing in particular for names, brackets and space.
data Token = Token {syntax :: Maybe Syntax, text :: Text}
    deriving (Eq, Show)

-- | The tokens of each line of the text, which are the text again when joined, a run of characters of one kind being one token. A string, a comment or a quasi-quotation that goes over several lines is in each of them; the code in a quasi-quotation's @#{…}@ is code.
highlight :: Text -> [[Token]]
highlight text = map (map (\(syntax, piece) -> Token syntax (Text.pack piece)) . merged) (lined (code (Text.unpack text)))

type Raw = (Maybe Syntax, String)

merged :: [Raw] -> [Raw]
merged = foldr step []
  where
    step (syntax, text) rest = case rest of
        (next, more) : others | next == syntax -> (syntax, text <> more) : others
        _ -> (syntax, text) : rest

lined :: [Raw] -> [[Raw]]
lined = reverse . map reverse . foldl' step [[]] . concatMap split
  where
    split (syntax, text) = case break (== '\n') text of
        (before, '\n' : after) -> (syntax, before) : (Nothing, "\n") : split (syntax, after)
        (before, _) -> [(syntax, before)]
    step rows token = case (token, rows) of
        ((_, "\n"), _) -> [] : rows
        ((_, ""), _) -> rows
        (_, row : above) -> (token : row) : above
        (_, []) -> [[token]]

code :: String -> [Raw]
code text = case text of
    [] -> []
    '{' : '-' : _ -> let (comment, rest) = blockComment 0 text in (Just Comment, comment) : code rest
    '"' : rest -> let (string, after) = stringBody rest in (Just StringLiteral, '"' : string) : code after
    '\'' : rest | Just (char, after) <- character rest -> (Just StringLiteral, '\'' : char) : code after
    '[' : rest | (name@(first : _), '|' : body) <- span quoterChar rest, isIdentStart first -> if name == "hs" then haskellQuotation body else quotation ('[' : name <> "|") body
    c : _
        | isSpace c -> let (space, rest) = span isSpace text in (Nothing, space) : code rest
        | isDigit c -> let (number, rest) = numberOf text in (Just NumberLiteral, number) : code rest
        | isIdentStart c -> let (word, rest) = span isIdentChar text in (if word `elem` keywords then Just Keyword else Nothing, word) : code rest
        | isSymbolChar c ->
            let (operator, rest) = span isSymbolChar text
             in if lineComment operator
                    then let (comment, after) = break (== '\n') text in (Just Comment, comment) : code after
                    else (Just Operator, operator) : code rest
        | otherwise -> (Nothing, [c]) : code (drop 1 text)

keywords :: [String]
keywords = ["case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import", "in", "infix", "infixl", "infixr", "instance", "let", "mdo", "module", "newtype", "of", "then", "type", "where"]

quoterChar :: Char -> Bool
quoterChar c = isIdentChar c || c == '.'

lineComment :: String -> Bool
lineComment operator = case operator of
    '-' : '-' : rest -> all (== '-') rest
    _ -> False

blockComment :: Int -> String -> (String, String)
blockComment depth text = case text of
    '{' : '-' : rest -> let (inside, after) = blockComment (depth + 1) rest in ("{-" <> inside, after)
    '-' : '}' : rest
        | depth <= 1 -> ("-}", rest)
        | otherwise -> let (inside, after) = blockComment (depth - 1) rest in ("-}" <> inside, after)
    c : rest -> let (inside, after) = blockComment depth rest in (c : inside, after)
    [] -> ([], [])

stringBody :: String -> (String, String)
stringBody text = case text of
    '\\' : c : rest -> let (inside, after) = stringBody rest in ('\\' : c : inside, after)
    '"' : rest -> ("\"", rest)
    c : rest -> let (inside, after) = stringBody rest in (c : inside, after)
    [] -> ([], [])

character :: String -> Maybe (String, String)
character text = case text of
    '\\' : c : rest | (escaped, '\'' : after) <- break (== '\'') rest -> Just ('\\' : c : escaped <> "'", after)
    c : '\'' : after | c /= '\\' && c /= '\n' -> Just ([c, '\''], after)
    _ -> Nothing

haskellQuotation :: String -> [Raw]
haskellQuotation body = (Nothing, "[hs|") : code inside <> closing
  where
    (inside, after) = breakQuotationEnd body
    closing = case after of
        [] -> []
        _ -> (Nothing, "|]") : code (drop 2 after)
    breakQuotationEnd text = case text of
        '|' : ']' : _ -> ([], text)
        c : rest -> let (before, rest') = breakQuotationEnd rest in (c : before, rest')
        [] -> ([], [])

quotation :: String -> String -> [Raw]
quotation opening body = (Just StringLiteral, opening) : go body
  where
    go text = case text of
        [] -> []
        '|' : ']' : rest -> (Just StringLiteral, "|]") : code rest
        '#' : '{' : rest -> let (inside, after) = braced (0 :: Int) rest in (Nothing, "#{") : code inside <> closing after
        c : rest ->
            let (literal, more) = break (`elem` "|#") rest
             in (Just StringLiteral, c : literal) : go more
    closing text = case text of
        '}' : rest -> (Nothing, "}") : go rest
        _ -> go text
    braced depth text = case text of
        '}' : _ | depth == 0 -> ([], text)
        c : rest ->
            let (inside, after) = braced (if c == '{' then depth + 1 else if c == '}' then depth - 1 else depth) rest
             in (c : inside, after)
        [] -> ([], [])

numberOf :: String -> (String, String)
numberOf text = case text of
    '0' : x : rest | x `elem` "xX", (digits, after) <- span (\c -> isHexDigit c || c == '_') rest, not (null digits) -> ('0' : x : digits, after)
    '0' : x : rest | x `elem` "oObB", (digits, after) <- span (\c -> isDigit c || c == '_') rest, not (null digits) -> ('0' : x : digits, after)
    _ ->
        let (whole, afterWhole) = span (\c -> isDigit c || c == '_') text
            (fraction, afterFraction) = case afterWhole of
                '.' : d : rest | isDigit d -> let (digits, after) = span isDigit (d : rest) in ('.' : digits, after)
                _ -> ("", afterWhole)
            (exponent', afterExponent) = case afterFraction of
                e : rest | e `elem` "eE", Just (sign, digits, after) <- signedDigits rest -> (e : sign <> digits, after)
                _ -> ("", afterFraction)
         in (whole <> fraction <> exponent', afterExponent)
  where
    signedDigits rest = case rest of
        s : d : more | s `elem` "+-", isDigit d -> let (digits, after) = span isDigit (d : more) in Just ([s], digits, after)
        d : _ | isDigit d -> let (digits, after) = span isDigit rest in Just ("", digits, after)
        _ -> Nothing

isSymbolChar :: Char -> Bool
isSymbolChar c
    | isAscii c = c `elem` "!#$%&*+./<=>?@\\^|-~:"
    | otherwise = isSymbol c || isPunctuation c

isIdentStart, isIdentChar :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'
isIdentChar c = isAlphaNum c || c == '_' || c == '\''
