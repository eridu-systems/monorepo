-- | Where the interpolations of a script of the @sh@ quasiquoter stand. Each is single-quoted when the script is made ('Replumb.Command.quote'), which is right where a word of the shell's may start: outside quotes, here-documents and comments, or inside a @$(…)@ there. One inside quotes closes them before it and opens them again after, so that its value is part of the quoted word, as it is.
--
-- A here-document whose delimiter is quoted is read as written, and a @#{…}@ in it is text, not an interpolation.
module Replumb.Internal.Command.Script (placeInterpolations) where

import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict qualified as State
import Data.IntMap.Strict qualified as IntMap
import Data.List (mapAccumL)
import Replumb.Internal.Interpolation (Piece (..))

data Frame = Bare Int | Double

data Standing = AsWritten | InQuotes Char

type Check = State.StateT (IntMap.IntMap Standing) (Either (Int, String))

-- | The pieces, with the quotes around each interpolation that stands in them closed and opened again, and each interpolation that stands in a here-document with a quoted delimiter turned back into the text @#{…}@; or why an interpolation of the script is somewhere its quoting would be wrong, with the offset of that interpolation. A quote that is never closed is left for the shell to refuse.
placeInterpolations :: [Piece] -> Either (Int, String) [Piece]
placeInterpolations pieces = placed <$> State.execStateT (scan [Bare 0] '\n' [] (concat streams)) IntMap.empty
  where
    (_, streams) = mapAccumL stream 0 pieces
    stream hole = \case
        Literal chunk -> (hole, Right <$> chunk)
        Interpolated _ _ -> (hole + 1 :: Int, [Left hole])
    offsets = [offset | Interpolated offset _ <- pieces]
    failAt :: Int -> String -> Check a
    failAt hole why = lift (Left (offsets !! hole, why))
    stands hole = State.modify' . IntMap.insert hole
    scan frames previous pending = \case
        [] -> pure ()
        Left hole : rest -> case frames of
            Double : _ -> stands hole (InQuotes '"') >> scan frames ' ' pending rest
            _ -> scan frames ' ' pending rest
        Right character : rest -> case (frames, character) of
            (Double : outer, '"') -> scan outer character pending rest
            (Double : _, '\\') -> scan frames character pending (drop 1 rest)
            (Double : _, '$') | Right '(' : after <- rest -> scan (Bare 0 : frames) '(' pending after
            (Double : _, '$') | Right '{' : after <- rest -> unbroken '}' after >>= scan frames '}' pending
            (Double : _, '`') -> unbroken '`' rest >>= scan frames '`' pending
            (Double : _, _) -> scan frames character pending rest
            (_, '\'') -> single rest >>= scan frames '\'' pending
            (_, '"') -> scan (Double : frames) character pending rest
            (_, '\\') -> scan frames character pending (drop 1 rest)
            (_, '#') | previous `elem` (" \t\n;&|(" :: String) -> scan frames '\n' pending (dropWhile (/= Right '\n') rest)
            (_, '<') | Right '<' : Right '<' : after <- rest -> scan frames '<' pending after
            (_, '<') | Right '<' : after <- rest -> let (delimiter, afterDelimiter) = delimiterOf after in scan frames 'x' (pending <> [delimiter]) afterDelimiter
            (_, '\n') | not (null pending) -> heredocs pending rest >>= scan frames '\n' []
            (Bare depth : outer, '(') -> scan (Bare (depth + 1) : outer) character pending rest
            (Bare depth : outer, ')') | depth > 0 -> scan (Bare (depth - 1) : outer) character pending rest
            (Bare 0 : outer@(_ : _), ')') -> scan outer character pending rest
            _ -> scan frames character pending rest
    single = \case
        [] -> pure []
        Right '\'' : rest -> pure rest
        Left hole : rest -> stands hole (InQuotes '\'') >> single rest
        _ : rest -> single rest
    unbroken closing = \case
        [] -> pure []
        Left hole : _ -> failAt hole inExpansion
        Right character : rest
            | character == closing -> pure rest
            | otherwise -> unbroken closing rest
    delimiterOf after =
        let unindented = dropWhile (`elem` [Right '-', Right ' ', Right '\t']) after
            (word, rest) = break (either (const True) (`elem` (" \t\n;&|><)" :: String))) unindented
            written = [character | Right character <- word]
            quoting = ("'\"\\" :: String)
         in ((filter (`notElem` quoting) written, any (`elem` quoting) written), rest)
    heredocs pending rest = case pending of
        [] -> pure rest
        delimiter : later -> body delimiter rest >>= heredocs later
    body (delimiter, quoted) rest =
        let (line, afterLine) = break (== Right '\n') rest
            holes = [hole | Left hole <- line]
            ends = null holes && [character | Right character <- dropWhile (== Right '\t') line] == delimiter || null afterLine
         in case holes of
                hole : _ | not quoted -> failAt hole inHeredoc
                _ -> do
                    when quoted (mapM_ (`stands` AsWritten) holes)
                    if ends then pure (drop 1 afterLine) else body (delimiter, quoted) (drop 1 afterLine)
    placed standings = concat (snd (mapAccumL (place standings) 0 pieces))
    place standings hole = \case
        Interpolated offset source -> (hole + 1,) case IntMap.lookup hole standings of
            Just AsWritten -> [Literal ("#{" <> source <> "}")]
            Just (InQuotes mark) -> [Literal [mark], Interpolated offset source, Literal [mark]]
            Nothing -> [Interpolated offset source]
        literal -> (hole, [literal])
    inExpansion = "an interpolation inside backquotes or a ${…} of the shell's, inside double quotes: write $(…) for backquotes, or put the value in a variable first"
    inHeredoc = "an interpolation inside a here-document that the shell expands, where it would be read as written: put the value in a file, or pass it as an argument, or quote the delimiter"
