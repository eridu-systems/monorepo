-- | Types as the search sees them: what an interface says of a name, and what a query says, in one small tree that can be matched, written and parsed. Type constructors are known by their occurrence names (@Map@, not @Data.Map.Internal.Map@), so that a query need not say where a type is from.
module Replumb.Internal.Search.Type (
    Type (..),
    Signature (..),
    Synonym (..),
    arrow,
    apply,
    spine,
    whnf,
    peel,
    constraints,
    normalise,
    tupleName,
    expand,
    render,
    renderSignature,
    parseSignature,
) where

import Codec.Serialise (Serialise)
import Data.Char qualified as Char
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)

-- | A type: a variable, a type constructor (its name, and the module it is defined in, which is empty for what a query says), an application, and a synonym applied, which holds the type as it was written and what it stands for.
data Type
    = Variable !Text
    | Constructor !Text !Text
    | Application !Type !Type
    | Alias Type Type
    deriving stock (Generic)

instance Serialise Type

-- | A type with the constraints that its variables must meet.
data Signature = Signature
    { context :: [Type]
    , body :: Type
    }
    deriving stock (Generic)

instance Serialise Signature

-- | What a type synonym stands for, by the names of its parameters.
data Synonym = Synonym
    { parameters :: [Text]
    , right :: !Type
    }
    deriving stock (Generic)

instance Serialise Synonym

-- | The type of functions from the first to the second.
arrow :: Type -> Type -> Type
arrow argument result = Application (Application (Constructor "->" "") argument) result

-- | The type applied to each of the arguments in turn.
apply :: Type -> [Type] -> Type
apply = foldl Application

-- | The head of an application and its arguments, as written: a synonym is not looked through.
spine :: Type -> (Type, [Type])
spine = go []
  where
    go arguments = \case
        Application function argument -> go (argument : arguments) function
        other -> (other, arguments)

-- | The type with the synonym at its root, if any, replaced by what it stands for.
whnf :: Type -> Type
whnf = \case
    Alias _ expanded -> whnf expanded
    other -> other

-- | The arguments of a function type, as many as it has however its synonyms expand, and its result.
peel :: Type -> ([Type], Type)
peel type_ = case whnf type_ of
    Application function result
        | Application arrowHead argument <- whnf function
        , Constructor "->" _ <- whnf arrowHead ->
            let (arguments, final) = peel result in (argument : arguments, final)
    other -> ([], other)

-- | The constraints that a context type stands for: a tuple of them is each of them, and an equality is none.
constraints :: Type -> [Type]
constraints type_ = case whnf type_ of
    Application _ _ -> case spine (whnf type_) of
        (Constructor name _, arguments)
            | isTuple name -> concatMap constraints arguments
            | name == "~" || name == "~~" -> []
        _ -> [type_]
    Constructor "()" _ -> []
    _ -> [type_]

isTuple :: Text -> Bool
isTuple name = "(," `Text.isPrefixOf` name

-- | The name of the tuple type constructor of that many components: @(,)@ for two.
tupleName :: Int -> Text
tupleName size = "(" <> Text.replicate (size - 1) "," <> ")"

-- | The one name that GHC's several spellings of a built-in type have: the list, the unit and the tuples, and the function arrow.
normalise :: Text -> Text
normalise name = case name of
    "List" -> "[]"
    "Unit" -> "()"
    "FUN" -> "->"
    _
        | Just digits <- Text.stripPrefix "Tuple" name
        , not (Text.null digits)
        , Text.all Char.isDigit digits ->
            tupleName (read (Text.unpack digits))
        | otherwise -> name

-- | The type with each synonym in it, whose definition the lookup has (by name and defining module), given the expansion beside what it was written as.
expand :: (Text -> Text -> Maybe Synonym) -> Type -> Type
expand lookupSynonym = go
  where
    go type_ = case spine type_ of
        (Constructor name home, arguments)
            | Just synonym <- lookupSynonym name home
            , (used, rest) <- splitAt (length synonym.parameters) arguments
            , length used == length synonym.parameters ->
                Alias type_ (go (apply (substitute (Map.fromList (zip synonym.parameters used)) synonym.right) rest))
        (function, arguments) -> apply function (map go arguments)
    substitute replacements = \case
        Variable name -> Map.findWithDefault (Variable name) name replacements
        Application function argument -> Application (substitute replacements function) (substitute replacements argument)
        other -> other

-- | A type as Haskell writes it, a synonym as it was written.
render :: Type -> Text
render = renderAt 0

-- | A signature as Haskell writes it, its constraints before a fat arrow.
renderSignature :: Signature -> Text
renderSignature Signature{context, body} = case context of
    [] -> render body
    [single] -> render single <> " => " <> render body
    several -> "(" <> Text.intercalate ", " (map render several) <> ") => " <> render body

renderAt :: Int -> Type -> Text
renderAt precedence = \case
    Alias written _ -> renderAt precedence written
    Variable name -> name
    Constructor name _ -> if isTuple name || name == "->" then "(" <> name <> ")" else name
    type_@(Application _ _) -> case spine type_ of
        (Constructor "->" _, [argument, result]) -> parenthesised (precedence > 0) (renderAt 1 argument <> " -> " <> renderAt 0 result)
        (Constructor "[]" _, [element]) -> "[" <> renderAt 0 element <> "]"
        (Constructor name _, arguments) | isTuple name, Text.length name - 1 == length arguments -> "(" <> Text.intercalate ", " (map (renderAt 0) arguments) <> ")"
        (function, arguments) -> parenthesised (precedence > 1) (Text.unwords (renderAt 2 function : map (renderAt 2) arguments))
  where
    parenthesised needed text = if needed then "(" <> text <> ")" else text

data Token = Name Text | Arrow | Fat | Open | Close | OpenList | CloseList | Comma | Dot
    deriving (Eq)

tokenise :: Text -> Either Text [Token]
tokenise text = case Text.uncons text of
    Nothing -> Right []
    Just (character, rest)
        | Char.isSpace character -> tokenise rest
        | Just more <- Text.stripPrefix "->" text -> (Arrow :) <$> tokenise more
        | Just more <- Text.stripPrefix "=>" text -> (Fat :) <$> tokenise more
        | character == '(' -> (Open :) <$> tokenise rest
        | character == ')' -> (Close :) <$> tokenise rest
        | character == '[' -> (OpenList :) <$> tokenise rest
        | character == ']' -> (CloseList :) <$> tokenise rest
        | character == ',' -> (Comma :) <$> tokenise rest
        | character == '.' -> (Dot :) <$> tokenise rest
        | Char.isAlpha character || character == '_' -> let (name, more) = qualified text in (Name name :) <$> tokenise more
        | otherwise -> Left ("unexpected " <> Text.singleton character)
  where
    qualified source =
        let (word, rest) = Text.span (\c -> Char.isAlphaNum c || c == '_' || c == '\'') source
         in case Text.uncons rest of
                Just ('.', after) | Just (next, _) <- Text.uncons after, Char.isAlpha next || next == '_' -> qualified after
                _ -> (word, rest)

-- | A signature as a user types it: the contexts, @forall@ and qualified names are all accepted, the qualifiers dropped.
parseSignature :: Text -> Either Text Signature
parseSignature text = do
    tokens <- tokenise text
    (first, rest) <- parseType (dropForall tokens)
    case rest of
        [] -> Right (Signature [] first)
        Fat : more -> do
            (final, after) <- parseType more
            if null after then Right (Signature (constraints first) final) else Left "more after the type"
        _ -> Left "more after the type"
  where
    dropForall = \case
        Name "forall" : rest -> drop 1 (dropWhile (/= Dot) rest)
        other -> other

type Parsed = Either Text (Type, [Token])

parseType :: [Token] -> Parsed
parseType tokens = do
    (function, rest) <- parseApplication tokens
    case rest of
        Arrow : more -> do
            (result, after) <- parseType more
            Right (arrow function result, after)
        _ -> Right (function, rest)

parseApplication :: [Token] -> Parsed
parseApplication tokens = parseAtom tokens >>= uncurry more
  where
    more function rest
        | startsAtom rest = parseAtom rest >>= \(argument, after) -> more (Application function argument) after
        | otherwise = Right (function, rest)
    startsAtom = \case
        Name _ : _ -> True
        Open : _ -> True
        OpenList : _ -> True
        _ -> False

parseAtom :: [Token] -> Parsed
parseAtom = \case
    Name name : rest
        | Just (first, _) <- Text.uncons name, Char.isUpper first -> Right (Constructor (normalise name) "", rest)
        | otherwise -> Right (Variable name, rest)
    OpenList : CloseList : rest -> Right (Constructor "[]" "", rest)
    OpenList : rest -> do
        (element, after) <- parseType rest
        case after of
            CloseList : more -> Right (Application (Constructor "[]" "") element, more)
            _ -> Left "unclosed ["
    Open : Close : rest -> Right (Constructor "()" "", rest)
    Open : Arrow : Close : rest -> Right (Constructor "->" "", rest)
    Open : rest -> do
        (first, after) <- parseType rest
        elements first [] after
    _ -> Left "a type is expected"
  where
    elements first more = \case
        Close : rest -> Right (case more of [] -> first; _ -> apply (Constructor (tupleName (length more + 1)) "") (first : reverse more), rest)
        Comma : rest -> do
            (next, after) <- parseType rest
            elements first (next : more) after
        _ -> Left "unclosed ("
