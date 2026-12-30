{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE NoOverloadedStrings #-}

-- | Just enough lexing of partial Haskell source to tell where brackets, layout blocks, and literals are, and what's left unfinished. A command quotation's text, @[sh|mpv --no-video f|]@, has no comments in it.
module Replumb.Internal.Completion.Lexer (
    Scan (..),
    Ending (..),
    Form (..),
    Context (..),
    Block (..),
    Layout (..),
    Keyword (..),
    scan,
    withoutParenthesis,
    closes,
    tidy,
    isIdentStart,
    isIdentChar,
) where

import Data.Char (isAlpha, isAlphaNum, isAscii, isLower, isPunctuation, isSpace, isSymbol)
import Data.List (dropWhileEnd)

-- | Where scanning the text ended.
data Scan
    = -- | At a @)@ that closes a paren opened before the text, with the text after it.
      Closed String
    | -- | At the end of the text, with what it's in the middle of, innermost first.
      Open Ending Form [Context]

-- | What the end of the text is in.
data Ending
    = InCode
    | -- | In a string literal, given from its opening quote.
      InString String
    | -- | In a comment or character literal.
      Elsewhere

-- | What the text is as a whole, going by what's outside every 'Context'.
data Form
    = Expression
    | -- | A statement that binds with @<-@.
      Bind
    | Declaration

-- | A bracket, layout block or keyword that the text is in the middle of.
data Context
    = -- | Opened by the bracket.
      Bracket Char
    | Block Block Layout
    | -- | An @if@, @then@, @case@, or @let@ that goes on with the keyword.
      Missing Keyword

-- | What a layout block holds.
data Block = Statements | Bindings | Alternatives

-- | How a layout block is delimited.
data Layout
    = -- | In braces.
      Explicit
    | -- | Aligned at the column, from 0.
      Implicit Int

-- | A keyword that a @Missing@ context waits for.
data Keyword = Then | Else | Of | In

data State = State
    { contexts :: [Context]
    , form :: Form
    , opening :: Maybe Block
    , column :: Int
    , leading :: Bool
    , command :: Maybe Int
    , interpolating :: Bool
    }

-- | Brackets in strings, character literals, comments and the text of quotations don't count, but for the code of @[hs|…|]@ and @[hsType|…|]@ and the @#{…}@ of a command quotation.
scan :: String -> Scan
scan = scanning True

scanning :: Bool -> String -> Scan
scanning interpolating = code (State [] Expression Nothing 0 True Nothing interpolating)

-- | Whether the text ends with the first @)@ that closes a paren opened before it.
closes :: String -> Bool
closes text = case scan text of
    Closed rest -> null rest
    Open{} -> False

-- | A statement typed between parentheses, without them.
withoutParenthesis :: String -> String
withoutParenthesis text = case text of
    '(' : inside | Closed "" <- scan inside -> init inside
    _ -> text

-- | The input without trailing whitespace, and without the spaces before a @)@ outside strings, comments and quotations (@[text|…|]@, whose text is as written, and so is a command's), which a completion leaves where the closing paren is typed after it.
tidy :: String -> String
tidy = dropWhileEnd isSpace . go ""
  where
    go before text = case text of
        ' ' : _
            | (spaces, ')' : _) <- span (== ' ') text, Open InCode _ _ <- scanning False (reverse before) -> go before (drop (length spaces) text)
        c : rest -> c : go (c : before) rest
        [] -> []

code :: State -> String -> Scan
code st text = case text of
    [] -> end InCode st
    '{' : '-' : rest -> block 1 (past "{-" st) rest
    c : rest
        | isSpace c -> code (past [c] st) rest
        | dashes (takeWhile isSymbolChar text), not (inCommand st) -> lineComment st text
        | otherwise -> begin st text

end :: Ending -> State -> Scan
end ending st = Open ending (form st) (contexts st)

begin :: State -> String -> Scan
begin st text = case opening st of
    Just b
        | '{' : rest <- text -> code (past "{" (push (Block b Explicit) st')) rest
        | otherwise -> token (push (Block b (Implicit (column st))) st') text
    Nothing
        | leading st -> token (align (column st) st') text
        | otherwise -> token st' text
  where
    st' = st{opening = Nothing, leading = False}

token :: State -> String -> Scan
token st text = case text of
    '"' : rest -> string text (past "\"" st) rest
    '\'' : rest -> char (past "'" st) rest
    '[' : rest
        | (name, '|' : body) <- span (\c -> isIdentChar c || c == '.') rest, interpolating st, name `elem` ["sh", "sh'", "cmd"] -> code (past ('[' : name <> "|") (push (Bracket '[') st{command = Just (length (contexts st) + 1)})) body
        | (name, '|' : body) <- span (\c -> isIdentChar c || c == '.') rest, isQuoter name -> quotation (past ('[' : name <> "|") st) body
    c : rest
        | c `elem` "([{" -> code (past [c] (push (Bracket c) st)) rest
        | c `elem` ")]}" -> case break delimits (contexts st) of
            (_, _ : outer) -> code (past [c] st{contexts = outer, command = if maybe False (> length outer) (command st) then Nothing else command st}) rest
            (_, [])
                | c == ')' -> Closed rest
                | otherwise -> code (past [c] st) rest
        | c == ';' -> code (past [c] (semicolon st)) rest
        | c == ',' -> code (past [c] (comma st)) rest
        | isIdentStart c ->
            let (word, rest') = span isIdentChar text in code (past word (keyword word st)) rest'
        | isSymbolChar c ->
            let (op, rest') = span isSymbolChar text in code (past op (operator op st)) rest'
        | otherwise -> code (past [c] st) rest
    [] -> end InCode st

isQuoter :: String -> Bool
isQuoter name =
    name `notElem` ["hs", "hsType"] && case reverse (takeWhile (/= '.') (reverse name)) of
        c : _ -> isLower c || c == '_'
        [] -> False

quotation :: State -> String -> Scan
quotation st text = case text of
    [] -> end Elsewhere st
    '|' : ']' : rest -> code (past "|]" st) rest
    c : rest -> quotation (past [c] st) rest

inCommand :: State -> Bool
inCommand st = command st == Just (length (contexts st))

past :: String -> State -> State
past consumed st = case consumed of
    [] -> st
    '\n' : rest -> past rest st{column = 0, leading = True}
    '\t' : rest -> past rest st{column = (column st `div` 8 + 1) * 8}
    _ : rest -> past rest st{column = column st + 1}

push :: Context -> State -> State
push context st = st{contexts = context : contexts st}

align :: Int -> State -> State
align col st = st{contexts = go (contexts st)}
  where
    go cs = case dropWhile missing cs of
        Block _ (Implicit n) : outer | n > col -> go outer
        aligned@(Block _ (Implicit n) : _) | n == col -> aligned
        _ -> cs

semicolon :: State -> State
semicolon st = case dropWhile missing (contexts st) of
    inBlock@(Block{} : _) -> st{contexts = inBlock}
    _ -> st

comma :: State -> State
comma st = case contexts st of
    Block Bindings (Implicit _) : Missing In : outer -> st{contexts = outer}
    _ -> st

keyword :: String -> State -> State
keyword word st = case word of
    "if" -> push (Missing Then) st
    "then" -> push (Missing Else) (resume Then st)
    "else" -> resume Else st
    "case" -> push (Missing Of) st
    "of" -> (resume Of st){opening = Just Alternatives}
    "let" -> (push (Missing In) st){opening = Just Bindings}
    "in" -> resume In st
    "where" -> st{opening = Just Bindings}
    "do" -> st{opening = Just Statements}
    "mdo" -> st{opening = Just Statements}
    _ -> st

resume :: Keyword -> State -> State
resume k st = case break (\c -> awaits c || delimits c) (contexts st) of
    (_, Missing _ : outer) -> st{contexts = outer}
    _ -> st
  where
    awaits c = case (c, k) of
        (Missing Then, Then) -> True
        (Missing Else, Else) -> True
        (Missing Of, Of) -> True
        (Missing In, In) -> True
        _ -> False

operator :: String -> State -> State
operator op st = case (contexts st, op, form st) of
    ([], "<-", Expression) -> st{form = Bind}
    ([], "=", _) -> st{form = Declaration}
    _ -> st

delimits :: Context -> Bool
delimits context = case context of
    Bracket _ -> True
    Block _ Explicit -> True
    _ -> False

missing :: Context -> Bool
missing context = case context of
    Missing _ -> True
    _ -> False

dashes :: String -> Bool
dashes op = case op of
    '-' : '-' : rest -> all (== '-') rest
    _ -> False

lineComment :: State -> String -> Scan
lineComment st text = case dropWhile (/= '\n') text of
    [] -> end Elsewhere st
    rest -> code st rest

block :: Int -> State -> String -> Scan
block nesting st text = case text of
    [] -> end Elsewhere st
    '-' : '}' : rest
        | nesting == 1 -> code (past "-}" st) rest
        | otherwise -> block (nesting - 1) (past "-}" st) rest
    '{' : '-' : rest -> block (nesting + 1) (past "{-" st) rest
    c : rest -> block nesting (past [c] st) rest

string :: String -> State -> String -> Scan
string literal st text = case text of
    [] -> end (InString literal) st
    '\\' : c : rest -> string literal (past ['\\', c] st) rest
    '"' : rest -> code (past "\"" st) rest
    c : rest -> string literal (past [c] st) rest

char :: State -> String -> Scan
char st text = case text of
    '\\' : c : rest -> case break (== '\'') rest of
        (_, []) -> end Elsewhere st
        (escaped, _ : after) -> code (past ('\\' : c : escaped ++ "'") st) after
    c : '\'' : rest -> code (past [c, '\''] st) rest
    [] -> end Elsewhere st
    _ -> code st text

-- | Whether an identifier can start with the character.
isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

-- | Whether an identifier can go on with the character.
isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

isSymbolChar :: Char -> Bool
isSymbolChar c
    | isAscii c = c `elem` "!#$%&*+./<=>?@\\^|-~:"
    | otherwise = isSymbol c || isPunctuation c
