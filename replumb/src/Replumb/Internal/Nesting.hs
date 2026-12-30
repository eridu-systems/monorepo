-- | Where a quotation ended before its writer meant it to: GHC ends one at the first closing bracket, that of a quotation in its text included.
module Replumb.Internal.Nesting (EndedEarly (..), endedEarly, nested) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.Maybe qualified as Maybe

-- | The quotation's name, and the offsets in the source of its opening and of the closing bracket that ended it.
data EndedEarly = EndedEarly {name :: String, opened :: Int, closed :: Int}
    deriving (Eq, Show)

-- | The quotation to blame for a @|]@ that closes nothing, which no Haskell has: the first with an opening left open in its text, or else the last before it.
endedEarly :: String -> Maybe EndedEarly
endedEarly = fmap fst . blamed

-- | The source with a backslash in each closing bracket of a quotation inside another's text, so that the outer one goes on after it; nothing if that leaves a bracket that closes nothing.
nested :: String -> Maybe String
nested source = case blamed source of
    Nothing -> Just source
    Just (EndedEarly{closed}, True) -> let (before, after) = splitAt (closed + 1) source in nested (before <> "\\" <> after)
    Just (_, False) -> Nothing

-- | The quotation to blame, and whether its text has an opening left open.
blamed :: String -> Maybe (EndedEarly, Bool)
blamed source = go [] source
  where
    offset rest = length source - length rest
    go before text = case text of
        [] -> Nothing
        '|' : ']' : _ | latest : _ <- before -> Just (Maybe.fromMaybe latest (List.find snd (reverse before)))
        '"' : rest | Just after <- pastString rest -> go before after
        _ : rest -> case opening text of
            Nothing -> go before rest
            Just (name, body) -> do
                (inside, closing) <- untilClosing body
                go ((EndedEarly{name, opened = offset text, closed = offset closing}, leavesOpen inside) : before) (drop 2 closing)

opening :: String -> Maybe (String, String)
opening text = do
    (name, body) <- span (\character -> Char.isAlphaNum character || character `elem` ("_'." :: String)) <$> List.stripPrefix "[" text
    (name,) <$> List.stripPrefix "|" body

untilClosing :: String -> Maybe (String, String)
untilClosing body = List.find (List.isPrefixOf "|]" . snd) (zip (List.inits body) (List.tails body))

leavesOpen :: String -> Bool
leavesOpen body = length (Maybe.mapMaybe opening rests) > length (filter escapedClosing rests)
  where
    rests = List.tails body
    escapedClosing rest = Maybe.isJust (List.stripPrefix "|\\" rest >>= List.stripPrefix "]" . dropWhile (== '\\'))

-- | What follows a string literal that ends on its line.
pastString :: String -> Maybe String
pastString = \case
    '"' : after -> Just after
    '\\' : _ : rest -> pastString rest
    '\n' : _ -> Nothing
    _ : rest -> pastString rest
    [] -> Nothing
