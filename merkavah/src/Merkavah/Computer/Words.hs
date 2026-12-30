-- | A window in words: what its things say, as text, and which of them some words mean.
module Merkavah.Computer.Words (
    Thing (..),
    Kind (..),
    written,
    Wanted (..),
    named,
    changed,
) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable qualified as Traversable
import Text.Read (readMaybe)

-- | A thing in a window, with what the program holds it by.
data Thing grip = Thing {kind :: Kind, name :: Text, states :: [Text], grip :: grip, children :: [Thing grip]}
    deriving (Eq, Show, Functor, Foldable, Traversable)

data Kind
    = -- | Text, which is its name.
      Plain
    | -- | Things in a line of text.
      Inline
    | -- | Things on lines of their own.
      Block
    | -- | Cells next to each other.
      Row
    | -- | What is clicked, and what it is called: a @button@.
      Control Text
    | -- | What is written in, what it is called, and what it has in it.
      Field Text Text
    deriving (Eq, Show)

-- | A line for each line of text and row of a table. What can be clicked or written in is in brackets.
written :: Thing grip -> Text
written = Text.unlines . lined . flow

data Flow = Break | Words Text | Bracket Text

flow :: Thing grip -> [Flow]
flow thing = case thing.kind of
    Plain -> [Words thing.name]
    Inline -> concatMap flow thing.children
    Row | not (any hasRow thing.children) -> [Break] <> List.intercalate [Words " | "] (filter (not . null . lined) (map (concatMap level . flow) thing.children)) <> [Break]
    Control _ -> Bracket (bracket thing) : concatMap flow (concatMap inner thing.children)
    Field _ _ -> [Bracket (bracket thing)]
    _ -> [Break] <> concatMap flow thing.children <> [Break]
  where
    hasRow inside = inside.kind == Row || any hasRow inside.children
    level = \case
        Break -> [Words " "]
        other -> [other]

-- | The outermost things in it that can be clicked or written in.
inner :: Thing grip -> [Thing grip]
inner thing
    | isActive thing = [thing]
    | otherwise = concatMap inner thing.children

lined :: [Flow] -> [Text]
lined = filter (not . Text.null) . map (Text.unwords . Text.words . Text.concat) . rows
  where
    rows flows = case break isBreak flows of
        (row, []) -> [spaced row]
        (row, _ : rest) -> spaced row : rows rest
    isBreak = \case
        Break -> True
        _ -> False
    spaced = \case
        Bracket one : rest@(Bracket _ : _) -> one : " " : spaced rest
        Bracket one : rest -> one : spaced rest
        Words one : rest@(Bracket _ : _) | not ("(" `Text.isSuffixOf` one) -> one : " " : spaced rest
        Words one : rest -> one : spaced rest
        Break : rest -> spaced rest
        [] -> []

bracket :: Thing grip -> Text
bracket thing = "[" <> Text.intercalate ", " (filter (not . Text.null) (said : thing.states)) <> "]"
  where
    said = case thing.kind of
        Control "link" | not (Text.null thing.name) -> thing.name
        Control called -> Text.unwords (filter (not . Text.null) [called, thing.name])
        Field called value -> Text.unwords (filter (not . Text.null) [called, Text.dropWhileEnd (== ':') thing.name]) <> ": " <> Text.intercalate " ⏎ " (Text.lines value)
        _ -> thing.name

isActive :: Thing grip -> Bool
isActive thing = case thing.kind of
    Control _ -> True
    _ -> isField thing

isField :: Thing grip -> Bool
isField thing = case thing.kind of
    Field _ _ -> True
    _ -> False

data Wanted = Anything | ToWriteIn
    deriving (Eq)

-- | A thing, by its place in the order of the window, and what it is in, innermost first.
data Found grip = Found {thing :: Thing (Int, grip), above :: [Thing (Int, grip)]}

-- | The thing that the words mean: the one of that name, else the one whose name has them, else the one whose name is among them where the rest is said around it or is what it is (@Delete Barley@, @Search button@). @Delete #2@ is the second that @Delete@ fits. Or why it isn't one.
named :: Wanted -> Text -> Thing grip -> Either Text (Thing grip)
named wanted query window = case Text.breakOnEnd "#" query of
    (before, number)
        | Just position <- readMaybe (Text.unpack number)
        , Just words' <- Text.stripSuffix "#" before ->
            maybe (Left (quoted words' <> " fits only " <> Text.pack (show (length (fitting words'))))) (Right . found) (if position < 1 then Nothing else Maybe.listToMaybe (drop (position - 1) (fitting words')))
    _ -> case fitting query of
        [one] -> Right (found one)
        [] -> Left (nothing <> foldMap (("; there is " <>) . Text.intercalate ", " . map (bracket . (.thing))) (atMost 10 near))
        several -> Left (Text.intercalate "\n  " (quoted query <> " fits " <> Text.pack (show (length several)) <> " things; say more of the one, or its number:" : zipWith (option several) [1 :: Int ..] (take 12 several)))
  where
    found candidate = snd <$> candidate.thing
    everything = go [] (snd (Traversable.mapAccumL (\count grip -> (count + 1, (count, grip))) 0 window))
    go above thing = Found{thing, above} : concatMap (go (thing : above)) (if isActive thing then concatMap inner thing.children else thing.children)
    active = filter (if wanted == ToWriteIn then isField . (.thing) else isActive . (.thing)) everything
    plain = if wanted == ToWriteIn then [] else filter ((== Plain) . (.thing.kind)) everything
    fitting words' = Maybe.fromMaybe [] (List.find (not . null) [filter (fit words') among | fit <- [isCalled, hasInName], among <- [active, plain]] `orElse` List.find (not . null) (map (sayingMore words') [active, plain]))
    orElse first second = maybe second Just first
    isCalled words' candidate = lower candidate.thing.name == lower words'
    hasInName words' candidate = not (null (terms words')) && terms words' `List.isInfixOf` terms candidate.thing.name
    sayingMore words' among = Map.foldr const [] (Map.mapKeysWith (<>) negate (Map.fromListWith (flip (<>)) [(length (terms candidate.thing.name), [candidate]) | candidate <- likely, asked `Set.isSubsetOf` described candidate]))
      where
        asked = Set.fromList (terms words')
        likely = filter (\candidate -> Set.fromList (terms candidate.thing.name) `Set.isSubsetOf` asked) among
        described candidate = Set.fromList (terms (Text.unwords ([candidate.thing.name, called candidate.thing.kind, around alike candidate] <> candidate.thing.states)))
          where
            alike = filter ((== lower candidate.thing.name) . lower . (.thing.name)) likely
    called = \case
        Control kind -> kind
        Field kind _ -> kind
        _ -> "text"
    nothing = (if wanted == ToWriteIn then "nothing to write in is called " else "nothing here says ") <> quoted query
    near = case filter (any (`elem` terms query) . terms . (.thing.name)) active of
        [] | wanted == ToWriteIn -> active
        some -> some
    option several number candidate = quoted (query <> " #" <> Text.pack (show number)) <> " " <> bracket' candidate.thing <> " in: " <> shortened (around several candidate)
    bracket' thing = if thing.kind == Plain then "text" else shortened (bracket thing)
    quoted words' = "\"" <> Text.strip words' <> "\""
    shortened text = if Text.length text > 100 then Text.take 100 text <> "…" else text

-- | What the largest thing around it says that has none of the others in it.
around :: [Found grip] -> Found grip -> Text
around others candidate = maybe "" (Text.unwords . Text.lines . written) (Maybe.listToMaybe (reverse (takeWhile alone candidate.above)))
  where
    alone thing = length (filter (`isIn` thing) others) <= 1
    isIn other thing = position other.thing >= position thing && position other.thing < position thing + length thing
    position thing = fst thing.grip

atMost :: Int -> [a] -> Maybe [a]
atMost most = \case
    [] -> Nothing
    some -> Just (take most some)

lower :: Text -> Text
lower = Text.unwords . Text.words . Text.toLower

-- | Its words without their punctuation, but for those that are nothing else.
terms :: Text -> [Text]
terms = map bare . Text.words . Text.toLower
  where
    bare word = case Text.dropAround (not . Char.isAlphaNum) word of
        "" -> word
        letters -> letters

-- | What is new in the second text (@+@) and gone from the first (@-@), or the second itself where that is shorter.
changed :: Text -> Text -> Text
changed before after
    | before == after = ""
    | Text.length differences < Text.length after = differences
    | otherwise = after
  where
    differences = Text.unlines (map ("- " <>) (Text.lines before `without` Text.lines after) <> map ("+ " <>) (Text.lines after `without` Text.lines before))
    without :: [Text] -> [Text] -> [Text]
    without some others = snd (List.mapAccumL left (Map.fromListWith (+) [(line, 1 :: Int) | line <- others]) some) >>= Maybe.maybeToList
    left counts line = case Map.lookup line counts of
        Just count | count > 0 -> (Map.insert line (count - 1) counts, Nothing)
        _ -> (counts, Just line)
