-- | Text with Haskell expressions in it, for the quasiquoters @[text|…|]@ and @[sh|…|]@ ("Replumb.Internal.Quotation"), which share how an interpolation is written.
--
-- @#{expression}@ puts the value of the expression in, through 'Replumb.Text.ToText', and @##{@ is a literal @#{@. A dollar sign is only that, so the shell's @${HOME}@ and @$(pwd)@ pass through. A @|\]@ in the text is a @|]@ that doesn't end the quotation (the lexer ends it at the first @|]@; each extra backslash before the bracket stays, so @|\\]@ is @|\]@). Nothing else is special, so the text may be a prompt, a notice or Haskell source. An expression ends at the @}@ that matches its @#{@, braces in string literals aside.
module Replumb.Internal.Interpolation (
    Piece (..),
    parseInterpolation,
    splitExpression,
    dedent,
    dedentLines,
    unescapeClosing,
) where

import Data.Char qualified as Char

-- | An interpolation holds the source of its expression, and the offset in the text where that starts.
data Piece = Literal String | Interpolated Int String
    deriving (Eq, Show)

-- | The pieces of the text, or why it isn't one and the offset where the trouble starts.
parseInterpolation :: String -> Either (Int, String) [Piece]
parseInterpolation source = go [] source
  where
    go literal = \case
        [] -> Right (finished literal [])
        '#' : '#' : '{' : rest -> go ('{' : '#' : literal) rest
        '#' : '{' : rest -> do
            (expression, after) <- either (Left . (length source - length rest - 2,)) Right (splitExpression rest)
            later <- go [] after
            Right (finished literal (Interpolated (length source - length rest) expression : later))
        character : rest -> go (character : literal) rest
    finished literal later = [Literal (reverse literal) | not (null literal)] <> later

-- | What follows a @#{@: the expression up to its closing brace, and what comes after that.
splitExpression :: String -> Either String (String, String)
splitExpression = go (0 :: Int) []
  where
    unclosed = Left "a #{ is never closed by a }"
    go depth done = \case
        [] -> unclosed
        '}' : after
            | depth == 0 -> Right (reverse done, after)
            | otherwise -> go (depth - 1) ('}' : done) after
        '{' : after -> go (depth + 1) ('{' : done) after
        '"' : after -> string depth ('"' : done) after
        character : after -> go depth (character : done) after
    string depth done = \case
        [] -> unclosed
        '\\' : escaped : after -> string depth (escaped : '\\' : done) after
        '"' : after -> go depth ('"' : done) after
        character : after -> string depth (character : done) after

-- | Writes a @|]@ for each @|\]@, a backslash fewer for each @|\\]@, and so on, on characters with their offsets.
unescapeClosing :: [(Int, Char)] -> [(Int, Char)]
unescapeClosing = \case
    bar@(_, '|') : rest | (_ : fewer, closing@((_, ']') : _)) <- span ((== '\\') . snd) rest -> bar : fewer <> unescapeClosing closing
    entry : rest -> entry : unescapeClosing rest
    [] -> []

-- | The block as 'dedent' has it, with the line break before a last line of white space, so that a block that closes on a line of its own is whole lines.
dedentLines :: String -> [(Int, Char)]
dedentLines source = dedent source <> [(length before, '\n') | all Char.isSpace final, '\n' : reversed <- [rest], let before = reverse reversed, '\n' `elem` before || not (all Char.isSpace before)]
  where
    (final, rest) = break (== '\n') (reverse source)

-- | The lines of a block of text, a first blank line and a last line of white space dropped, each character with its offset in the block. A block that starts on its own line (its first line is blank) also loses the indentation its lines share; one that starts right after the opening quote keeps every space, so that text to match against, an @edit@'s old text, can be indented.
dedent :: String -> [(Int, Char)]
dedent source = joined kept
  where
    kept = dropLast (dropFirst (linesFrom 0 source))
    joined = \case
        [] -> []
        [entry] -> strip entry
        entry@(start, line) : rest -> strip entry <> [(start + length line, '\n')] <> joined rest
    strip (start, line) = if blank line then [] else zip [start + indentation ..] (drop indentation line)
    indentation = case [length (takeWhile (== ' ') line) | (_, line) <- kept, not (blank line)] of
        indents@(_ : _) | startsOnOwnLine -> minimum indents
        _ -> 0
    startsOnOwnLine = case linesFrom 0 source of
        (_, first) : _ -> blank first
        [] -> False
    dropFirst = \case
        (_, first) : rest | blank first -> rest
        other -> other
    dropLast ls = case reverse ls of
        (_, final) : rest | blank final -> reverse rest
        _ -> ls
    blank = all Char.isSpace
    linesFrom offset input = case break (== '\n') input of
        (before, _ : after) -> (offset, before) : linesFrom (offset + length before + 1) after
        (before, []) -> [(offset, before)]
