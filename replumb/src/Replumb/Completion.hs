{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE NoOverloadedStrings #-}

-- | Tab completion of names in scope, and of string literals by the type the input expects there.
module Replumb.Completion (
    Suggestions (..),
    Candidate (..),
    Detail (..),
    suggest,
    suggestIn,
    describeIn,
    initials,
    Scan (..),
    Ending (..),
    scan,
    withoutParenthesis,
    tidy,
) where

import Control.Monad.Catch (bracket_, handleAll)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isControl, isLower, isSpace, isUpper, toLower)
import Data.Foldable (asum, toList)
import Data.List (elemIndex, isPrefixOf, sortOn)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC (
    Ghc,
    InteractiveImport (IIDecl),
    Name,
    RdrName (..),
    TcRnExprMode (TM_Inst),
    compileExpr,
    exprType,
    findModule,
    getContext,
    getInteractiveDynFlags,
    getModuleInfo,
    getNamePprCtx,
    getRdrNamesInScope,
    handleSourceError,
    mkModuleName,
    modInfoExports,
    moduleNameString,
    parseName,
    setContext,
    simpleImportDecl,
    typeKind,
 )
import GHC.Core.TyCo.Ppr (pprSigmaType)
import GHC.Driver.Env (HscEnv (hsc_dflags), hscSetFlags, mkInteractiveHscEnv)
import GHC.Driver.Monad (popLogHookM, pushLogHookM, reflectGhc, reifyGhc, withTempSession)
import GHC.Driver.Session (GeneralFlag (Opt_DeferTypeErrors), gopt_set, initSDocContext)
import GHC.Hs.Doc (WithHsDocIdentifiers (hsDocString))
import GHC.Hs.DocString (renderHsDocStrings)
import GHC.Types.Name (getOccString)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Utils.Outputable (Depth (AllTheWay), SDoc, mkUserStyle, ppr, showSDocOneLine)
import Replumb.Complete (Completion (..), Literal (..), Names (..))
import Replumb.Entry (Kind, indicator)
import Replumb.Internal.Completion.Cache (Cache, remembered)
import Replumb.Internal.Completion.Haddock (summary)
import Replumb.Internal.Completion.Lexer (
    Block (..),
    Context (..),
    Ending (..),
    Form (..),
    Keyword (..),
    Layout (..),
    Scan (..),
    isIdentChar,
    isIdentStart,
    scan,
    tidy,
    withoutParenthesis,
 )
import Replumb.Internal.REPL.Docs qualified as Docs
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import System.FilePath (dropTrailingPathSeparator, takeFileName)
import Text.Read (readMaybe)
import Unsafe.Coerce (unsafeCoerce)

-- | Ways to replace the end of the text before the cursor.
data Suggestions = Suggestions
    { replacing :: Int
    -- ^ how many characters
    , written :: String
    -- ^ what they replace, as the candidates would write it
    , candidates :: [Candidate]
    }

-- | A way to complete the input, with how to list it and what to show once it is selected.
data Candidate = Candidate
    { replacement :: String
    , label :: String
    -- ^ for listing it
    , detail :: IO (Maybe Detail)
    -- ^ for when it's selected
    , isName :: Bool
    -- ^ whether it is a name in scope, which has a detail
    , kind :: Maybe Kind
    -- ^ what a path is, when it completes one, which the label already marks as a listing does
    }

-- | What's shown for a selected identifier.
data Detail = Detail
    { signature :: String
    -- ^ its type, or its kind if it's a type
    , doc :: Maybe String
    -- ^ the start of its documentation
    }

-- | Completes the identifier or string literal before the cursor, whether or not the literal is closed, along with any unquoted word stuck to the end of a closed one. A word where a token can start is first completed as a literal's contents, if the type there has completions for it. Where nothing's typed, that's a literal if the type there has completions, and otherwise any name in scope.
suggest :: Cache -> String -> Ghc Suggestions
suggest cache before = case scan before of
    Open (InString literal) _ _ -> maybe (pure none) (literalAt literal) (contents literal)
    Open InCode _ _
        | Just completing <- importLine cache before -> completing
        | otherwise -> orElse code =<< unquoted
    _ -> pure none
  where
    (preceding, word) = splitWord before
    unquoted = case reverse preceding of
        '"' : earlier
            | Open (InString literal) _ _ <- scan (reverse earlier)
            , Just text <- contents literal ->
                literalAt (literal ++ '"' : word) (text ++ word)
        _
            | null word || midToken preceding -> pure none
            | otherwise -> literalAt word word
    code
        | Just name <- identifierAt before = identifiers cache name
        | Just emptyList <- emptyListAt before = pure emptyList
        | midToken before = pure none
        | otherwise = orElse (identifiers cache "") =<< literalAt "" ""
    literalAt token = literals cache (take (length before - length token) before) token
    contents literal = readMaybe (literal ++ "\"")

none :: Suggestions
none = Suggestions 0 "" []

orElse :: Ghc Suggestions -> Suggestions -> Ghc Suggestions
orElse fallback suggestions
    | null (candidates suggestions) = fallback
    | otherwise = pure suggestions

identifiers :: Cache -> String -> Ghc Suggestions
identifiers cache prefix = do
    names <- remembered cache "names" (Set.toAscList . Set.fromList . mapMaybe identifier <$> getRdrNamesInScope)
    session <- reifyGhc pure
    qualified <- if '.' `elem` prefix then exportedUnder cache prefix else pure []
    qualifiers <- if '.' `elem` prefix then moduleNames cache else if null prefix then pure [] else topModules <$> moduleNames cache
    let candidate name = Candidate (name ++ " ") name (reflectGhc (describe name) session) True Nothing
        offered name = '.' `elem` prefix || '.' `notElem` name
        scoped = filter offered (if null qualified then names else Set.toAscList (Set.fromList (qualified ++ names)))
        qualifier name = Candidate (name ++ ".") name (pure Nothing) False Nothing
    pure (Suggestions (length prefix) prefix (ranked ([(rank prefix name, candidate name) | name <- scoped] ++ [(rank prefix name, qualifier name) | name <- qualifiers, qualifiedBy prefix name])))

modules :: Cache -> String -> Ghc Suggestions
modules cache prefix = do
    names <- moduleNames cache
    let candidate name = Candidate (name ++ " ") name (pure Nothing) False Nothing
    pure (Suggestions (length prefix) prefix (ranked [(rank prefix name, candidate name) | name <- names]))

topModules :: [String] -> [String]
topModules names = Set.toAscList (Set.fromList (map (takeWhile (/= '.')) names))

moduleNames :: Cache -> Ghc [String]
moduleNames cache = remembered cache "modules" (map Text.unpack . Set.toAscList <$> Unimported.visibleModules)

qualifiedBy :: String -> String -> Bool
qualifiedBy prefix name = lower prefix `isPrefixOf` lower name || length typed >= 3 || take 1 typed == take 1 (splitDots (lower name))
  where
    typed = splitDots (lower prefix)

lower :: String -> String
lower = map toLower

-- | How well the name goes on from the prefix, if it does: the best is 0, and any that has its case is better than one that doesn't.
rank :: String -> String -> Maybe Int
rank prefix name = elemIndex True [starts id, partsMatch id typed full, starts lower, partsMatch lower typed full]
  where
    starts cased = cased prefix `isPrefixOf` cased name
    typed = splitDots prefix
    full = splitDots name

ranked :: [(Maybe Int, a)] -> [a]
ranked values = map snd (sortOn fst [(place, value) | (Just place, value) <- values])

-- | Whether each part starts with what is typed of it, or its initials do, as the function makes their case.
partsMatch :: (String -> String) -> [String] -> [String] -> Bool
partsMatch cased typed full = length typed == length full && and (zipWith (\part whole -> any ((cased part `isPrefixOf`) . cased) [whole, initials whole]) typed full)

exportedUnder :: Cache -> String -> Ghc [String]
exportedUnder cache prefix = case break (== '.') (reverse prefix) of
    (_, '.' : reversed) -> handleAll (const (pure [])) do
        let qualifier = splitDots (reverse reversed)
            matches name = case qualifier of
                [only] -> lower only == lower name
                _ -> partsMatch lower qualifier (splitDots name)
        visible <- moduleNames cache
        concat <$> traverse exportsOf (take 8 [name | name <- visible, matches name])
    _ -> pure []
  where
    exportsOf name = do
        info <- getModuleInfo =<< findModule (mkModuleName name) Nothing
        pure [name ++ '.' : text | exported <- maybe [] modInfoExports info, let text = getOccString exported, any isIdentStart (take 1 text)]

importLine :: Cache -> String -> Maybe (Ghc Suggestions)
importLine cache before = case words line of
    "import" : rest -> Just case dropWhile (`elem` ["safe", "qualified"]) rest of
        [] | endsInSpace -> modules cache ""
        [word] | not endsInSpace, all (\c -> isIdentChar c || c == '.') word -> modules cache word
        _ -> pure none
    _ -> Nothing
  where
    line = reverse (takeWhile (/= '\n') (reverse before))
    endsInSpace = any isSpace (take 1 (reverse line))

splitDots :: String -> [String]
splitDots text = case break (== '.') text of
    (part, _ : rest) -> part : splitDots rest
    (part, []) -> [part]

-- | The first letters of the parts of a name, which camelCase and snake_case divide: @putStrLn@ is @pSL@.
initials :: String -> String
initials name = concat (zipWith first (' ' : name) name)
  where
    first previous c
        | c == '_' = ""
        | previous == '_' || previous == ' ' = [c]
        | isUpper c && (isLower previous || previous `elem` ['0' .. '9']) = [c]
        | otherwise = ""

-- | The candidates for the end of the text, asked of the REPL's session, which is also where a name's detail is asked.
suggestIn :: REPL.REPL host -> String -> IO (Either REPLFailure.REPLFailure Suggestions)
suggestIn repl before = fmap withDetails <$> REPL.onSession repl (suggest repl.completionCache before)
  where
    withDetails suggestions = suggestions{candidates = map described suggestions.candidates}
    described candidate
        | candidate.isName = candidate{detail = describeIn repl candidate.label}
        | otherwise = candidate

-- | What there is to show of a name in scope.
describeIn :: REPL.REPL host -> String -> IO (Maybe Detail)
describeIn repl name = either (const Nothing) id <$> REPL.onSession repl (describe name)

describe :: String -> Ghc (Maybe Detail)
describe name =
    quietly . handleAll (const (pure Nothing)) . withTempSession mkInteractiveHscEnv $ do
        signature' <-
            handleSourceError
                (const (rendered . ppr . snd =<< typeKind True name))
                (rendered . pprSigmaType =<< exprType TM_Inst name)
        names <- parseName name
        docs <- asum <$> traverse documentation (toList names)
        pure (Just (Detail signature' docs))

documentation :: Name -> Ghc (Maybe String)
documentation name = do
    docs <- Docs.docsOf name
    pure $ case docs of
        Right (Just strings)
            | text@(_ : _) <- summary (renderHsDocStrings (map hsDocString strings)) -> Just text
        _ -> Nothing

rendered :: SDoc -> Ghc String
rendered sdoc = do
    dflags <- getInteractiveDynFlags
    context <- getNamePprCtx
    pure (showSDocOneLine (initSDocContext dflags (mkUserStyle context AllTheWay)) sdoc)

identifier :: RdrName -> Maybe String
identifier name = case name of
    Unqual occ -> word (occNameString occ)
    Qual m occ -> ((moduleNameString m ++ ".") ++) <$> word (occNameString occ)
    _ -> Nothing
  where
    word text = case text of
        c : _ | isIdentStart c -> Just text
        _ -> Nothing

emptyListAt :: String -> Maybe Suggestions
emptyListAt before = case reverse before of
    '[' : earlier | quotes <- takeWhile (== '\'') earlier, length quotes <= 2 -> Just (Suggestions (length quotes + 1) (quotes ++ "[") [Candidate (quotes ++ "[]") "[]" (pure Nothing) False Nothing])
    _ -> Nothing

identifierAt :: String -> Maybe String
identifierAt before = case reverse (takeWhile (\c -> isIdentChar c || c == '.') (reverse before)) of
    token | c : _ <- dropWhile (== '\'') token, isIdentStart c -> Just (dropWhile (== '\'') token)
    _ -> Nothing

literals :: Cache -> String -> String -> String -> Ghc Suggestions
literals cache preceding token contents = do
    literal <- maybe (pure (Literal NoNames [])) (completionsAt cache contents) (asExpression (preceding ++ hole))
    named <- case literal.wanted of
        NoNames -> pure []
        NamesInScope -> namesAt contents
        NamesAndModules -> fmap (sortOn (\(Candidate _ name _ _ _) -> not (contents `isPrefixOf` name))) $ (<>) <$> (filter (\(Candidate _ _ _ isName _) -> isName) <$> namesAt contents) <*> modulesAt contents
    pure (Suggestions (length token) (opened contents) (map candidate literal.completions ++ named))
  where
    candidate (Completion text done described kind) =
        Candidate (opened text ++ "\"" ++ (if done then " " else "")) (listed text kind) (pure (fmap (`Detail` Nothing) described)) False kind
    listed text = maybe text \kind -> takeFileName (dropTrailingPathSeparator text) ++ Text.unpack (indicator kind)
    namesAt text = do
        let word = reverse (takeWhile (\c -> isIdentChar c || c == '.') (reverse text))
            before = take (length text - length word) text
        suggestions <- identifiers cache word
        pure [Candidate (opened (before ++ (if isName then name else replacement)) ++ (if isName then "\"" else "")) (before ++ name) detail isName Nothing | Candidate replacement name detail isName _ <- candidates suggestions]
    modulesAt text = do
        suggestions <- modules cache text
        pure [Candidate (opened name ++ "\"") name detail False Nothing | Candidate _ name detail _ _ <- candidates suggestions]

opened :: String -> String
opened text = '"' : concatMap escape text

completionsAt :: Cache -> String -> String -> Ghc Literal
completionsAt cache contents input = do
    completer <- remembered cache ("completer:" ++ input) (compiled input)
    liftIO (handleAll (const (pure (Literal NoNames []))) (completer contents))

compiled :: String -> Ghc (String -> IO Literal)
compiled input =
    quietly $
        handleAll (const (pure (\_ -> pure (Literal NoNames [])))) $
            withTempSession (deferTypeErrors . mkInteractiveHscEnv) $ do
                context <- getContext
                setContext (IIDecl (simpleImportDecl (mkModuleName "Replumb.Complete")) : context)
                unsafeCoerce <$> compileExpr ("Replumb.Complete.completionsFor (\\" ++ hole ++ " ->\n" ++ input ++ "\n)")

deferTypeErrors :: HscEnv -> HscEnv
deferTypeErrors env = hscSetFlags (gopt_set (hsc_dflags env) Opt_DeferTypeErrors) env

quietly :: Ghc a -> Ghc a
quietly = bracket_ (pushLogHookM (const (\_ _ _ _ -> pure ()))) popLogHookM

hole :: String
hole = "hekhal_hole"

asExpression :: String -> Maybe String
asExpression input = case scan input of
    Open InCode form contexts ->
        let (start, outer) = wrapping form
         in Just (start ++ input ++ concatMap ending (contexts ++ outer))
    _ -> Nothing

wrapping :: Form -> (String, [Context])
wrapping form = case form of
    Expression -> ("", [])
    Bind -> ("do\n", [Block Statements (Implicit 0)])
    Declaration -> ("let\n", [Block Bindings (Implicit 0), Missing In])

ending :: Context -> String
ending context = case context of
    Bracket '(' -> ")"
    Bracket '[' -> "]"
    Bracket _ -> "}"
    Block Statements Explicit -> "\n; " ++ filler ++ " }"
    Block Statements (Implicit col) -> "\n" ++ replicate col ' ' ++ filler
    Block _ Explicit -> "}"
    Block _ (Implicit _) -> ""
    Missing Then -> " then " ++ filler ++ " else " ++ filler
    Missing Else -> " else " ++ filler
    Missing Of -> " of _ -> " ++ filler
    Missing In -> " in " ++ filler

filler :: String
filler = "Prelude.undefined"

midToken :: String -> Bool
midToken before = case reverse before of
    c : _ -> isIdentChar c || c `elem` ")]}\"'"
    [] -> False

splitWord :: String -> (String, String)
splitWord text = (reverse earlier, reverse word)
  where
    (word, earlier) = span inWord (reverse text)
    inWord c = not (isSpace c) && c `notElem` "\"'`()[]{},;"

escape :: Char -> String
escape c
    | c == '"' || c == '\\' = ['\\', c]
    | isControl c = init (drop 1 (show [c]))
    | otherwise = [c]
