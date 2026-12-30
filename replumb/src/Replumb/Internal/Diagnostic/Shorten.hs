-- | GHC's error texts said in a line. There is a short form for each of the common errors (an ambiguous type, a missing instance, a type mismatch, a wrong number of arguments, a name that isn't in scope), and for any other the message trimmed of what GHC adds around it.
module Replumb.Internal.Diagnostic.Shorten (Finding, Missing (..), Sort (..), shorten, combine, said, isStringVersusText, missingName) where

import Control.Applicative (asum, (<|>))
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Replumb.Internal.Quoter (explanation, quoterNamed)

-- | What an error says. Ambiguities about the same type variable are one finding, so that @1 + "a"@ has one.
data Finding
    = Ambiguity Text.Text [Text.Text] [Text.Text]
    | Said [Text.Text]
    | StringVersusText Text.Text
    | NotInScope Missing [Text.Text]
    | -- | A field that its record hasn't, or that isn't in scope.
      NoField Missing
    | -- | A module that no package in scope has, and GHC's lines.
      NoModule Text.Text [Text.Text]

-- | A name that isn't in scope, qualified as it was written, and what it would be. A field's is qualified with its record's type.
data Missing = Missing {sort :: Sort, name :: Text.Text}
    deriving (Eq, Ord, Show)

data Sort = AValue | AConstructor | AType | AModule | AField
    deriving (Eq, Ord, Show)

-- | The finding for an error, from the paragraphs of its message and hints.
shorten :: [Text.Text] -> Finding
shorten paragraphs =
    Maybe.fromMaybe (Said whole) . asum $
        [arity flat, ambiguity first, undetermined flat, absentField first, missingInstance first, mismatch first, notInScope flat, notExported first, stringLiteral first, noModule whole first]
  where
    whole = filter (not . Text.null) (unwrapped . dropBlocks . Text.lines <$> shortened)
    shortened = shortenNames <$> paragraphs
    flat = Text.unwords . Text.words <$> shortened
    first = Text.unwords (take 1 flat)
    unwrapped = Text.unwords . fmap Text.strip

-- | The findings, those about the same ambiguous type variable made one, at the place of the first.
combine :: [(place, Finding)] -> [(place, Finding)]
combine = \case
    [] -> []
    (place, Ambiguity variable subjects classes) : rest ->
        let (same, others) = List.partition (\(_, found) -> case found of Ambiguity other _ _ -> other == variable; _ -> False) rest
            more = [(subject, class_) | (_, Ambiguity _ subject class_) <- same]
         in (place, Ambiguity variable (List.nub (subjects <> concatMap fst more)) (List.nub (classes <> concatMap snd more))) : combine others
    other : rest -> other : combine rest

-- | The name that the finding is about, if it is one that isn't in scope.
missingName :: Finding -> Maybe Missing
missingName = \case
    NotInScope name _ -> Just name
    NoModule name _ -> Just (Missing AModule name)
    NoField field -> Just field
    _ -> Nothing

-- | The lines of a finding: its first, and what it continues with. The function says what to write for a name that isn't in scope, which goes before GHC's suggestions.
said :: (Missing -> Maybe Text.Text) -> Finding -> [Text.Text]
said remedy = \case
    NotInScope unknown suggestions -> [unscoped unknown (remedy unknown) suggestions]
    NoModule name found -> take 1 found <> Maybe.maybeToList (remedy (Missing AModule name)) <> drop 1 found
    NoField field -> let (record, name) = Text.breakOnEnd "." field.name in [Text.dropEnd 1 record <> " has no field " <> name <> maybe " in scope" (\hint -> " (" <> hint <> ")") (remedy field)]
    Ambiguity _ subjects classes -> ["can't tell the type of " <> Text.intercalate ", " subjects <> " (needs " <> Text.intercalate ", " classes <> ")"]
    Said found -> found
    StringVersusText found -> [found]

-- | Whether it is a String where a Text is wanted, or the other way round.
isStringVersusText :: Finding -> Bool
isStringVersusText = \case
    StringVersusText _ -> True
    _ -> False

noModule :: [Text.Text] -> Text.Text -> Maybe Finding
noModule whole text = (\(name, _) -> NoModule name whole) <$> ((Text.stripPrefix "Could not find module " text <|> Text.stripPrefix "Could not load module " text) >>= quoted)

stringLiteral :: Text.Text -> Maybe Finding
stringLiteral text
    | "lexical error at character '\\n'" `Text.isPrefixOf` text = Just (Said [text <> " (a string literal is one line: write a newline as \\n, or put lines of text in [text|…|])"])
    | otherwise = Nothing

ambiguity :: Text.Text -> Maybe Finding
ambiguity text = do
    (variable, afterVariable) <- Text.stripPrefix "Ambiguous type variable " text >>= quoted
    (subject, afterSubject) <- Text.breakOn " prevents the constraint " <$> Text.stripPrefix " arising from " afterVariable
    (constraint, _) <- Text.stripPrefix " prevents the constraint " afterSubject >>= quoted
    let inner = unparenthesized constraint
        class_ = case Text.words (Text.dropEnd (Text.length variable) inner) of
            [single] | variable `Text.isSuffixOf` inner -> single
            _ -> inner
    pure (Ambiguity variable [Maybe.fromMaybe subject (subjectName subject)] [class_])

-- | The ambiguity as GHC says it where the statement's own type has a constraint, such as the 'IsString' of a @show@: as a missing instance, with a note.
undetermined :: [Text.Text] -> Maybe Finding
undetermined paragraphs = do
    text <- Maybe.listToMaybe paragraphs
    (constraint, rest) <- (Text.stripPrefix "No instance for " text <|> Text.stripPrefix "Could not deduce " text) >>= quoted
    let (class_, variable) = Text.breakOn " " (unparenthesized constraint)
    subject <- Text.stripPrefix " arising from " rest >>= subjectName
    if any (("The type variable `" <> Text.strip variable <> "' is ambiguous") `Text.isInfixOf`) paragraphs then Just (Ambiguity (Text.strip variable) [subject] [class_]) else Nothing

absentField :: Text.Text -> Maybe Finding
absentField text = do
    (constraint, _) <- (Text.stripPrefix "No instance for " text <|> Text.stripPrefix "Could not deduce " text) >>= quoted
    (_, afterQuote) <- Text.breakOn "\"" <$> afterClass (unparenthesized constraint) >>= Text.uncons . snd
    let (field, rest) = Text.breakOn "\"" afterQuote
        record = firstType (Text.strip (Text.drop 1 rest))
    pure $
        if startsWith Char.isLower record
            then Said ["can't tell the type of the record whose field " <> field <> " this is: give it a signature"]
            else NoField (Missing AField (unparenthesized record <> "." <> field))
  where
    afterClass constraint = case Text.breakOn "HasField " constraint of
        (_, "") -> Nothing
        (_, found) -> Just found
    startsWith matches = maybe False (matches . fst) . Text.uncons
    firstType type_ = Maybe.fromMaybe type_ (List.find (\taken -> Text.count "(" taken == Text.count ")" taken && Text.count "[" taken == Text.count "]" taken) (drop 1 (List.scanl' (\taken word -> Text.strip (taken <> " " <> word)) "" (Text.words type_))))

missingInstance :: Text.Text -> Maybe Finding
missingInstance text = do
    (constraint, rest) <- (Text.stripPrefix "No instance for " text <|> Text.stripPrefix "Could not deduce " text) >>= quoted
    let (class_, type_) = Text.breakOn " " (unparenthesized constraint)
        subject = Text.stripPrefix " arising from " rest >>= subjectName
        missing = ["missing an argument?" | "(maybe you haven't applied a function to enough arguments?)" `Text.isInfixOf` rest]
        notes = Text.intercalate "; " (Maybe.maybeToList subject <> missing)
        given = unparenthesized (Text.strip type_)
        plain = "no " <> class_ <> " instance for " <> given <> if Text.null notes then "" else " (" <> notes <> ")"
        explained = do
            function <- subject
            accepted <- lookup class_ preludeClasses
            pure (function <> " works on " <> accepted <> ", not " <> given)
    pure (Said [Maybe.fromMaybe plain explained])

preludeClasses :: [(Text.Text, Text.Text)]
preludeClasses = [("Sized", "Text, String or a Foldable"), ("Sequence", "Text or a list")]

mismatch :: Text.Text -> Maybe Finding
mismatch text =
    asum
        [ do
            (expected, afterExpected) <- Text.stripPrefix "Couldn't match expected type " text >>= quoted
            (actual, _) <- Text.stripPrefix " with actual type " afterExpected >>= quoted
            pure (between expected actual ("expected " <> expected <> ", got " <> actual <> heldPath expected actual))
        , do
            (left, afterLeft) <- Text.stripPrefix "Couldn't match type " text >>= quoted
            (right, _) <- Text.stripPrefix " with " afterLeft >>= quoted
            pure (between left right (left <> " doesn't match " <> right <> heldPath left right <> Text.concat [" (a block runs in one monad: liftIO makes an IO action fit a monad that can run IO, but an IO block can't run " <> other <> " actions)" | other <- [if left == "IO" then right else left], "IO" `elem` [left, right], other /= "IO"]))
        ]
  where
    between left right
        | any isString [left, right] && any isText [left, right] = StringVersusText
        | otherwise = Said . pure
    isString = (`elem` ["[Char]", "String", "FilePath", "[[Char]]", "[String]", "[FilePath]"])
    isText = (`elem` ["Text", "[Text]"])

heldPath :: Text.Text -> Text.Text -> Text.Text
heldPath left right
    | any isGlob [left, right] && any (`elem` ["String", "[Char]", "FilePath"]) [left, right] = " (a path held in a variable: write literal path)"
    | any isGlob [left, right] && "Text" `elem` [left, right] = " (a path held in a variable: write literal (Text.unpack path))"
    | otherwise = ""
  where
    isGlob type_ = "Glob" `Text.isSuffixOf` type_

arity :: [Text.Text] -> Maybe Finding
arity = asum . fmap one
  where
    one text = do
        (subject, afterSubject) <- (Text.stripPrefix "The function " text <|> Text.stripPrefix "The lambda expression " text) >>= quoted
        (verb, afterVerb) <- (" is applied to",) <$> Text.stripPrefix " is applied to " afterSubject <|> (" has",) <$> Text.stripPrefix " has " afterSubject
        let (given, afterGiven) = Text.breakOn " visible argument" afterVerb
        (type_, afterType) <- Text.stripPrefix ", but its type " (Text.dropWhile (/= ',') afterGiven) >>= quoted
        let takes = case dropWhile (`elem` ["has", "only"]) (Text.words afterType) of
                word : _ -> word
                [] -> ""
        pure (Said [subject <> verb <> " " <> given <> (if given == "one" then " argument" else " arguments") <> ", but " <> type_ <> " takes " <> takes])

notInScope :: [Text.Text] -> Maybe Finding
notInScope paragraphs = do
    text <- Maybe.listToMaybe paragraphs
    unknown <- asum [variable text, constructor text, general text]
    let found = concat [allQuoted rest | paragraph <- paragraphs, Just rest <- [Text.stripPrefix "Perhaps use " paragraph]]
    pure (NotInScope unknown [suggestion | suggestion <- found, maybe True (`notElem` found) (Text.stripPrefix "Prelude." suggestion)])
  where
    variable text = Missing AValue . Text.takeWhile (/= ' ') <$> Text.stripPrefix "Variable not in scope: " text
    constructor text = Missing AConstructor . Text.takeWhile (/= ' ') <$> Text.stripPrefix "Data constructor not in scope: " text
    general text = do
        rest <- Text.stripPrefix "Not in scope: " text
        (name, _) <- quoted rest
        let kind = Text.strip (Text.takeWhile (/= '`') rest)
        pure (Missing (if kind == "type constructor or class" then AType else if kind == "data constructor" then AConstructor else AValue) name)

unscoped :: Missing -> Maybe Text.Text -> [Text.Text] -> Text.Text
unscoped Missing{sort, name} remedy suggestions = case quoterNamed (Maybe.fromMaybe name (Text.stripPrefix "Replumb.Text." name)) of
    Just quoter -> name <> " is " <> explanation quoter <> "; it is not in scope as a name"
    Nothing -> kind <> name <> " is not in scope" <> maybe "" (\hint -> " (" <> hint <> ")") (remedy <|> suggested)
  where
    kind = case sort of
        AValue -> ""
        AConstructor -> "constructor "
        AType -> "type "
        AModule -> "module "
        AField -> "field "
    suggested = if null suggestions then Nothing else Just ("did you mean " <> Text.intercalate ", " suggestions <> "?")

notExported :: Text.Text -> Maybe Finding
notExported text = do
    (_, afterModule) <- Text.stripPrefix "Module " text >>= quoted
    (name, _) <- Text.stripPrefix " does not export " afterModule >>= quoted
    quoter <- quoterNamed name
    pure (Said [name <> " is " <> explanation quoter])

allQuoted :: Text.Text -> [Text.Text]
allQuoted text = case quoted text of
    Just (name, rest) -> name : allQuoted rest
    Nothing -> []

quoted :: Text.Text -> Maybe (Text.Text, Text.Text)
quoted text = do
    (_, afterBacktick) <- Text.uncons . snd . Text.breakOn "`" $ text
    listToMaybeFirst [(before, Text.drop 1 rest) | (before, rest) <- Text.breakOnAll "'" afterBacktick, closes (Text.drop 1 rest)]
  where
    closes after = Maybe.maybe True ((`elem` (" .,);:\n" :: String)) . fst) (Text.uncons after)
    listToMaybeFirst = Maybe.listToMaybe

subjectName :: Text.Text -> Maybe Text.Text
subjectName subject = asum [("literal " <>) . fst <$> (Text.stripPrefix "the literal " subject >>= quoted), fst <$> (Text.stripPrefix "a use of " subject >>= quoted)]

unparenthesized :: Text.Text -> Text.Text
unparenthesized text = case Text.uncons text of
    Just ('(', inner) | Just (middle, ')') <- Text.unsnoc inner, balanced middle -> middle
    _ -> text
  where
    balanced = go (0 :: Int) . Text.unpack
    go depth = \case
        [] -> depth == 0
        '(' : more -> go (depth + 1) more
        ')' : more -> depth > 0 && go (depth - 1) more
        _ : more -> go depth more

dropBlocks :: [Text.Text] -> [Text.Text]
dropBlocks = \case
    [] -> []
    line : rest
        | any (`Text.isPrefixOf` Text.strip line) dropped -> dropBlocks (dropWhile (\next -> indentation next > indentation line) rest)
        | otherwise -> Text.replace "(possibly incorrect indentation or mismatched brackets)" "(indentation or brackets?)" line : dropBlocks rest
  where
    indentation = Text.length . Text.takeWhile (== ' ')
    dropped = ["In the ", "In a ", "In an ", "Relevant bindings include", "Probable fix:", "Potentially matching instance", "Use -fprint", "(Use -fprint", "Use -v", "bound by", "from the context:"]

shortenNames :: Text.Text -> Text.Text
shortenNames text = case Text.breakOn "GHC." text of
    (before, rest)
        | Text.null rest -> before
        | boundary before -> before <> shortenNames (withoutModules rest)
        | otherwise -> before <> "GHC." <> shortenNames (Text.drop 4 rest)
  where
    boundary before = Maybe.maybe True (\(_, final) -> not (nameCharacter final || final == '.')) (Text.unsnoc before)
    nameCharacter character = Char.isAlphaNum character || character `elem` ("_'" :: String)
    withoutModules rest = case Text.span nameCharacter rest of
        (name, more)
            | Just ('.', after) <- Text.uncons more, Just (initial, _) <- Text.uncons name, Char.isUpper initial -> withoutModules after
        _ -> rest
