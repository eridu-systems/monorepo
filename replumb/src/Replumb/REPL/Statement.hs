-- | Input to the repl, run as GHCi runs it: an import, a statement or declarations. A statement in the host's monad runs as well as one of type @IO a@, and an expression's value is bound to @it@ and shown.
--
-- A statement is compiled with the session held, run without it, and its bindings are added to the scope once it has finished, with the session held again: other statements, and queries of the session, run while it does. A statement compiled before another has bound a name doesn't see it, and a name that a running statement binds is not in scope until it has ended. An input's items see what its earlier ones bound, whatever other input has bound to the same names meanwhile ("Replumb.Internal.REPL.Seeing").
--
-- Loading the RC file discards the bindings of earlier input. Each item that ran is given to the host with what it is and its source as typed ('Item'), so that a host can run its imports, declarations and @let@s again.
module Replumb.REPL.Statement (
    Host (..),
    ExecResult (..),
    Ran (..),
    Item (..),
    Kind (..),
    Bound (..),
    Hidden (..),
    Bridge.Captured (..),
    execute,
    Ending (..),
    endOfInput,
    binders,
    mentionsIt,
) where

import Control.Applicative ((<|>))
import Control.Exception qualified as Exception
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.Aeson qualified as Aeson
import Data.Char qualified as Char
import Data.Foldable (traverse_)
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import GHC qualified
import GHC.Clock qualified as Clock
import GHC.Core.Class qualified as GHC (className)
import GHC.Core.Predicate qualified as GHC (getClassPredTys_maybe)
import GHC.Core.TyCon qualified as GHC (tyConName)
import GHC.Core.Type qualified as GHC (isForAllTy, isTyVarTy, splitAppTy_maybe, splitTyConApp_maybe, tyConsOfType)
import GHC.Data.Bag qualified as GHC (bagToList)
import GHC.Data.OrdList qualified as GHC (toOL)
import GHC.Data.StringBuffer qualified as GHC (stringToStringBuffer)
import GHC.Driver.Config qualified as GHC (initEvalOpts)
import GHC.Driver.Config.Parser qualified as GHC (initParserOpts)
import GHC.Driver.DynFlags qualified as GHC (wopt_unset, xopt_set)
import GHC.Driver.Env qualified as GHC (hscInterp, mkInteractiveHscEnv, runInteractiveHsc)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Errors.Types qualified as GHC (GhcMessage (GhcPsMessage), hoistTcRnMessage)
import GHC.Driver.Flags qualified as GHC (WarningFlag (..))
import GHC.Driver.Main qualified as GHC (getHscEnv, hscParseStmtWithLocation, hscParsedStmt, ioMsgMaybe)
import GHC.Driver.Monad qualified as GHC (modifySession)
import GHC.Exts qualified as Exts
import GHC.Generics qualified as Generics
import GHC.Iface.Env qualified as GHC (lookupNameCache)
import GHC.Linker.Loader qualified as GHC (extendLoadedEnv)
import GHC.Parser.Lexer qualified as GHC (ParseResult (PFailed, POk), ParserOpts, Token (ITvarid), lexTokenStream)
import GHC.Parser.PostProcess qualified as GHC (cvTopDecls)
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..), extendInteractiveContextWithIds)
import GHC.Runtime.Eval.Types qualified as GHC (IcGlobalRdrEnv (..))
import GHC.Runtime.Interpreter qualified as GHC (evalStmt, mkFinalizedHValue)
import GHC.Runtime.Interpreter.Types qualified as GHC (Interp)
import GHC.Tc.Module qualified as GHC (tcRnExpr)
import GHC.Tc.Utils.TcType qualified as GHC (isUnitTy, tcSplitSigmaTy)
import GHC.Types.Id qualified as GHC (setIdName)
import GHC.Types.Name qualified as GHC (getOccString, nameOccName)
import GHC.Types.Name.Occurrence qualified as GHC (mkVarOcc, occNameString)
import GHC.Types.Name.Reader qualified as GHC (GlobalRdrEltX (..), ImpDeclSpec (..), ImportSpec (..), LookupGRE (..), WhichGREs (..), globalRdrEnvElts, greName, lookupGRE, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SourceError qualified as GHC (SourceError, mkSrcErr)
import GHC.Types.SrcLoc qualified as GHC (mkRealSrcLoc)
import GHC.Types.Unique.Set qualified as GHC (nonDetEltsUniqSet)
import GHC.Utils.Outputable qualified as GHC (ppr)
import GHCi.Message qualified as GHC (EvalExpr (..), EvalOpts, EvalResult (..), EvalStatus_ (..), fromSerializableException)
import GHCi.RemoteTypes qualified as GHC (mkRemoteRef)
import Language.Haskell.TH.LanguageExtensions qualified as LangExt
import Language.Haskell.TH.Syntax qualified as TH
import Replumb.Command qualified as Command
import Replumb.Display qualified as Display
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.REPL.Colon qualified as Colon
import Replumb.Internal.REPL.Deriving qualified as Deriving
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.Internal.REPL.Input qualified as Input
import Replumb.Internal.REPL.Native qualified as Native
import Replumb.Internal.REPL.Seeing qualified as Seeing
import Replumb.Internal.REPL.Types qualified as Types
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.Internal.Rewrite qualified as Rewrite
import Replumb.Internal.Session qualified as Session
import Replumb.Message qualified as Message
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Part qualified as Part
import System.IO qualified as IO
import Unsafe.Coerce qualified as Unsafe

-- | The monad the host's statements run in, by its type constructor, the context that a statement is compiled with ('Session.snapshot', which holds how it runs host actions), what makes the running of a statement the part that its caller can interrupt, what takes the parts of a value that are made long before its last, if the value needn't be whole, and what loads a module of the name from its source.
data Host = Host {monad :: TH.Name, context :: IO Session.Context, interruptible :: forall a. IO a -> IO a, early :: Maybe (Display.Display -> IO ()), settingMade :: IORef.IORef Bool, loadSource :: GHC.ModuleName -> Text.Text -> IO ()}

-- | The names the input bound, and the value of its last expression if no statement ran after it, as 'Display.toDisplay' of its type says, or by 'show', or its type if it has neither (an expression of type @()@ shows nothing). The value of an expression that a later statement follows is given to the statement's output ('Session.emitValue') before that statement runs, so that output and values read in order. Of a value whose first parts the host took early, it is the rest.
data ExecResult = ExecResult {bound :: [Text.Text], shown :: Maybe Display.Display}
    deriving (Eq, Show)

-- | An item of input that ran, with the names that it bound to values that can be serialised, what it had in scope of what earlier input made, what it made, and what its names now hide.
data Ran = Ran {item :: Item, bounds :: [Bound], scope :: Part.Shown, part :: Part.Part, hides :: [Hidden]}

-- | A name that meant an import's until an item bound it, and the qualified name that still does.
data Hidden = Hidden {name :: Text.Text, qualified :: Text.Text}

-- | What an item is, the names it bound together and its source as typed.
data Item = Item {kind :: Kind, names :: [Text.Text], source :: Text.Text}
    deriving (Eq, Show, Generics.Generic)

instance Aeson.ToJSON Item
instance Aeson.FromJSON Item

-- | What an item is. Running an import, a declaration or a @let@ again does nothing but bind the same names; a 'Setting' is a statement that changed the scope or the language extensions (@unscope@, @enable@, @disable@, and the colon commands @:module +M@, @:module -M@, @:set -XLambdaCase@ that are sugar for them), which running again does in the same order, or a module; an 'Action' is any other statement: an expression, a bind (@x <- action@), or a colon command that asks a question.
data Kind = Import | Declaration | Let | Setting | Action
    deriving (Eq, Show, Generics.Generic)

instance Aeson.ToJSON Kind
instance Aeson.FromJSON Kind

-- | A name that an action bound, with its value serialised when the action is run: a name whose type has no 'Serialise.Serialise' instance (a handle, a function) has no 'Bound'. The action is interruptible as the statement is.
data Bound = Bound
    { name :: Text.Text
    , serialised :: IO Bridge.Captured
    , derivedly :: GHC.Ghc (Maybe (IO Bridge.Captured, Part.Shown))
    -- ^ Serialises it with instances derived for the types of the input that have none, which no code has: 'Replumb.REPL.rebind' needs to be told of these types. Nothing once the name is another value's.
    , glimpsed :: GHC.Ghc (IO (Maybe Text.Text))
    -- ^ Some of what 'show' says of it.
    }

-- | Runs the input, which may hold many items: imports, statements and declarations, in order, as the body of a module with GHCi's statements among its declarations. GHC's lexer and parser take it apart ("Replumb.Internal.REPL.Input"): an item ends at a semicolon, written or made by layout at the column of the first token, so @x <- foo; print x@ is two items, and what GHC doesn't take it rejects with its own message, at the line and column of the input, before any item runs if a quotation ended early is the cause ('Input.endedEarly'). A whole quotation in the text of another is its text ('Input.nesting'). A statement or declaration may qualify a name with any module the session can see (@Data.Map.empty@) without importing it. A module with a header, which takes the rest of the input, is loaded as a file is. Imports that follow one another change the scope once, and declarations that follow one another (a type signature and the clauses of a function, mutually recursive functions, a class and its instances) are one item, compiled together. Each item's bindings stay when a later one fails, which the failure names with its number and line, as does the history, which is given each item's entries as they come. What the input binds is all that its items bound, and what it shows is the value of its last expression, unless another statement runs after it, which writes it to the output first. The session is held only by what is given to the first argument to run, which is the compiling of a statement and the adding of what it bound, never its running.
execute :: (forall a. GHC.Ghc a -> IO a) -> Host -> (Ran -> IO ()) -> Text.Text -> IO ExecResult
execute held host ran typed = do
    options <- parserOptions
    let input = Input.nesting options (Text.unpack typed)
    traverse_ (Exception.throwIO . rejection) (Input.endedEarly options input)
    own <- IORef.newIORef Seeing.nothing
    let locked :: GHC.Ghc a -> IO a
        locked step = do
            (result, bound) <- IORef.readIORef own >>= \before -> held (Seeing.seeing before step)
            result <$ IORef.writeIORef own bound
    go locked (1 :: Int) [] Nothing (Input.cursor options input)
  where
    rejection messages = GHC.mkSrcErr (GHC.GhcPsMessage <$> messages)
    parserOptions = GHC.initParserOpts <$> held GHC.getInteractiveDynFlags
    go :: (forall a. GHC.Ghc a -> IO a) -> Int -> [Text.Text] -> Maybe Display.Display -> Input.Cursor -> IO ExecResult
    go locked index names pending from = do
        options <- parserOptions
        case Input.next options from of
            Right Nothing -> pure ExecResult{bound = names, shown = pending}
            Left Input.Rejected{line, source, messages}
                | index > 1 -> Exception.throwIO (REPLFailure.ItemFailure index line (Text.pack source) (Exception.toException (rejection messages)))
                | otherwise -> Exception.throwIO (rejection messages)
            Right (Just (first, afterFirst)) -> do
                let (items, after) = collected options first afterFirst
                    source = foldr1 above (NonEmpty.map (.source) items)
                unshown <- if startsRunning first.parsed then Nothing <$ traverse_ Session.emitValue pending else pure pending
                Exception.try (run locked host options source items) >>= \case
                    Right (result, given) -> do
                        ran given
                        go locked (index + 1) (names <> result.bound) (result.shown <|> unshown) after
                    Left exception
                        | index > 1 || (NonEmpty.last items).more -> Exception.throwIO (REPLFailure.ItemFailure index first.line (Text.pack source) exception)
                        | otherwise -> Exception.throwIO (exception :: Exception.SomeException)

-- A comment would go on in a comment right below it.
above :: String -> String -> String
above source below = source <> (if "--" `List.isPrefixOf` dropWhile Char.isSpace below then "\n\n" else "\n") <> below

startsRunning :: Input.Parsed -> Bool
startsRunning = \case
    Input.ParsedStatement _ -> True
    Input.ParsedModule _ -> True
    Input.ParsedCommand -> True
    _ -> False

collected :: GHC.ParserOpts -> Input.Item -> Input.Cursor -> (NonEmpty Input.Item, Input.Cursor)
collected options first from = case Input.next options from of
    Right (Just (following, later)) | sameGroup first.parsed following.parsed -> let (rest, after) = collected options following later in (NonEmpty.cons first rest, after)
    _ -> (pure first, from)
  where
    sameGroup (Input.ParsedImport _) (Input.ParsedImport _) = True
    sameGroup (Input.ParsedDeclaration _) (Input.ParsedDeclaration _) = True
    sameGroup _ _ = False

run :: (forall a. GHC.Ghc a -> IO a) -> Host -> GHC.ParserOpts -> String -> NonEmpty Input.Item -> IO (ExecResult, Ran)
run locked host options source items@(first :| _) = fmap (\(kind, result, step) -> (result, Ran{item = Item{kind, names = result.bound, source = Text.pack source}, bounds = step.bounds, scope = step.scope, part = step.part, hides = step.hides})) case first.parsed of
    Input.ParsedImport _ -> bindingNothing Import <$ locked (includeImports [GHC.unLoc declaration | Input.ParsedImport declaration <- parsed])
    Input.ParsedDeclaration _ -> (\step -> (Declaration, ExecResult{bound = map nameText step.names, shown = Nothing}, step)) <$> locked (Unimported.importingQualifiers declared (declarations options declared))
    Input.ParsedStatement parsedStatement -> statement (qualifying parsedStatement) host options parsedStatement
    Input.ParsedModule name -> bindingNothing Setting <$ host.loadSource name (Text.pack source <> "\n")
    Input.ParsedCommand -> case Colon.parse (Text.pack source) of
        Left why -> Exception.throwIO (REPLFailure.SourceRejected why)
        Right (Colon.Query query) ->
            locked (queried (Text.unpack query)) >>= \case
                Nothing -> pure (bindingNothing Action)
                Just parsedStatement -> statement (qualifying parsedStatement) host options parsedStatement
        Right (Colon.AddImports modules) -> bindingNothing Setting <$ locked (traverse_ (addImport . ("import " <>) . Text.unpack) modules)
  where
    parsed = map (.parsed) (NonEmpty.toList items)
    declared = concat [found | Input.ParsedDeclaration found <- parsed]
    qualifying :: GHC.GhciLStmt GHC.GhcPs -> (forall a. GHC.Ghc a -> IO a)
    qualifying node ghc = locked (Unimported.importingQualifiers node ghc)

-- | How a block of input ends: it is one expression, or has items before the expression it ends in, or doesn't end in one.
data Ending = SingleExpression | BlockEndingInExpression | NoExpression

-- | How the input ends: a block is statements that end in an expression, nothing else among them.
endOfInput :: Text.Text -> GHC.Ghc Ending
endOfInput input = do
    options <- GHC.initParserOpts <$> GHC.getInteractiveDynFlags
    pure case traverse statementOf (Input.itemsOf options (Text.unpack input)) of
        Just statements@(_ : _)
            | GHC.BodyStmt{} <- GHC.unLoc (last statements) -> if length statements == 1 then SingleExpression else BlockEndingInExpression
        _ -> NoExpression
  where
    statementOf = \case
        Right Input.Item{parsed = Input.ParsedStatement parsedStatement} -> Just parsedStatement
        _ -> Nothing

-- | The names that the input binds, constructors, fields and methods among them, as far as its parse tells: not those that a splice makes, nor any of an item that GHC doesn't take.
binders :: Text.Text -> GHC.Ghc [Text.Text]
binders input = do
    options <- GHC.initParserOpts <$> GHC.getInteractiveDynFlags
    pure [Text.pack (GHC.occNameString (GHC.rdrNameOcc name)) | Right item <- Input.itemsOf options (Input.nesting options (Text.unpack input)), name <- boundBy item.parsed]

-- | Whether the input has the identifier @it@, outside its strings and comments.
mentionsIt :: Text.Text -> GHC.Ghc Bool
mentionsIt input = do
    options <- GHC.initParserOpts <$> GHC.getInteractiveDynFlags
    pure case GHC.lexTokenStream options (GHC.stringToStringBuffer (Input.nesting options (Text.unpack input))) (GHC.mkRealSrcLoc "<interactive>" 1 1) of
        GHC.POk _ tokens -> or [name == "it" | GHC.L _ (GHC.ITvarid name) <- tokens]
        GHC.PFailed _ -> False

boundBy :: Input.Parsed -> [GHC.RdrName]
boundBy = \case
    Input.ParsedStatement parsed -> GHC.collectLStmtBinders GHC.CollNoDictBinders parsed
    Input.ParsedDeclaration found -> concatMap declared found
    _ -> []
  where
    declared (GHC.L location declaration) = case declaration of
        GHC.ValD _ binding -> GHC.collectHsBindBinders GHC.CollNoDictBinders binding
        GHC.TyClD _ typeOrClass ->
            let GHC.TyDeclBinders{tyDeclMainBinder, tyDeclATs, tyDeclOpSigs, tyDeclConsWithFields = GHC.LConsWithFields{consWithFieldIndices, consFields}} = GHC.hsLTyClDeclBinders (GHC.L location typeOrClass)
             in map GHC.unLoc (map fst (tyDeclMainBinder : tyDeclATs) <> tyDeclOpSigs <> map fst consWithFieldIndices) <> map (GHC.unLoc . GHC.foLabel . GHC.unLoc) (Foldable.toList consFields)
        _ -> []

type Outcome = (Kind, ExecResult, Step)

bindingNothing :: Kind -> Outcome
bindingNothing kind = (kind, ExecResult{bound = [], shown = Nothing}, nothingMade)

includeImports :: [GHC.ImportDecl GHC.GhcPs] -> GHC.Ghc ()
includeImports imports = GHC.getContext >>= Imports.setImports . \context -> foldl' (flip Imports.including) context imports

addImport :: String -> GHC.Ghc ()
addImport source = GHC.parseImportDecl source >>= includeImports . pure

declarations :: GHC.ParserOpts -> [GHC.LHsDecl GHC.GhcPs] -> GHC.Ghc Step
declarations options parsed = do
    before <- GHC.hsc_IC <$> GHC.getSession
    names <- Rewrite.expanded options (GHC.cvTopDecls (GHC.toOL parsed)) >>= Native.declarations
    part <- Part.made (GHC.ic_mod_index before) . GHC.hsc_IC <$> GHC.getSession
    pure Step{names, bounds = [], scope = Part.shown before, part, hides = hiding before names}

queried :: String -> GHC.Ghc (Maybe (GHC.GhciLStmt GHC.GhcPs))
queried query = do
    hscEnv <- GHC.getSession
    MonadIO.liftIO (GHC.runInteractiveHsc hscEnv (GHC.hscParseStmtWithLocation "<interactive>" 1 query))

statement :: (forall a. GHC.Ghc a -> IO a) -> Host -> GHC.ParserOpts -> GHC.GhciLStmt GHC.GhcPs -> IO Outcome
statement locked host options parsed = do
    IORef.writeIORef host.settingMade False
    expanded <- locked (Rewrite.expanded options parsed)
    (result, step) <- runParsed locked host expanded
    made <- IORef.readIORef host.settingMade
    pure case GHC.unLoc expanded of
        _ | made -> (Setting, result{bound = []}, withoutValues step)
        GHC.LetStmt{} -> (Let, result, withoutValues step)
        _ -> (Action, result, step)
  where
    withoutValues Step{names, scope, part, hides} = Step{names, bounds = [], scope, part, hides}

runParsed :: (forall a. GHC.Ghc a -> IO a) -> Host -> GHC.GhciLStmt GHC.GhcPs -> IO (ExecResult, Step)
runParsed locked host@Host{interruptible, early} parsed = do
    (result, planned) <- locked (plan host.monad parsed)
    let around :: GHC.Ghc a -> GHC.Ghc a
        around = maybe id (const keepMonomorphismRestriction) result
    (step, forcing) <- runOne locked around host planned (maybe nothingShown (showIt early) result)
    shown <- interruptible forcing `Exception.catch` \exception -> locked (failing exception step.names) >> Exception.throwIO exception
    pure (ExecResult{bound = map nameText step.names, shown}, step)

-- | Frees what a statement that failed had made: its @it@, if it has one, is its exception from then on.
failing :: Exception.SomeException -> [GHC.Name] -> GHC.Ghc ()
failing exception names = do
    Native.forgetExpressions
    session <- GHC.getSession
    let interpreter = GHC.hscInterp session
    MonadIO.liftIO do
        failure <- GHC.mkRemoteRef (Unsafe.unsafeCoerce (Exception.throw exception :: Exts.Any)) >>= GHC.mkFinalizedHValue interpreter
        GHC.extendLoadedEnv interpreter [(name, failure) | name <- names, nameText name == "it"]
        -- unevaluated, it would hold on to the code
        () <$ Exception.evaluate (GHC.ic_fix_env (GHC.hsc_IC session))

data Step = Step {names :: [GHC.Name], bounds :: [Bound], scope :: Part.Shown, part :: Part.Part, hides :: [Hidden]}

nothingMade :: Step
nothingMade = Step{names = [], bounds = [], scope = mempty, part = mempty, hides = []}

-- What the names meant in the scope before they were bound. One that earlier input had bound hid its import then.
hiding :: GHC.InteractiveContext -> [GHC.Name] -> [Hidden]
hiding before names =
    [ Hidden{name, qualified = Text.pack (GHC.moduleNameString (GHC.is_as declaration)) <> "." <> name}
    | bound <- names
    , let name = nameText bound
    , name /= "it"
    , declaration : _ <- [[declaration | element <- GHC.lookupGRE (GHC.igre_env (GHC.ic_gre_cache before)) (GHC.LookupOccName (GHC.nameOccName bound) GHC.SameNameSpace), GHC.ImpSpec{GHC.is_decl = declaration} <- GHC.bagToList (GHC.gre_imp element), not (GHC.is_qual declaration)]]
    ]

nothingShown :: GHC.Ghc (IO (Maybe Display.Display))
nothingShown = pure (pure Nothing)

runOne :: (forall a. GHC.Ghc a -> IO a) -> (forall a. GHC.Ghc a -> GHC.Ghc a) -> Host -> GHC.GhciLStmt GHC.GhcPs -> GHC.Ghc (IO result) -> IO (Step, IO result)
runOne locked around host@Host{interruptible} parsed afterwards =
    locked (around (compiled host parsed)) >>= \case
        Nothing -> (nothingMade,) <$> locked afterwards
        Just statement' -> do
            values <- interruptible (evaluated statement') `Exception.catch` \exception -> locked (failing exception []) >> Exception.throwIO exception
            locked do
                names <- committed statement' values
                part <- Part.made (GHC.ic_mod_index statement'.scope) . GHC.hsc_IC <$> GHC.getSession
                bounds <- boundValues interruptible statement'.ids
                (Step{names, bounds, scope = Part.shown statement'.scope, part, hides = hiding statement'.scope names},) . Session.withContext statement'.context <$> afterwards

keepMonomorphismRestriction :: GHC.Ghc a -> GHC.Ghc a
keepMonomorphismRestriction action = do
    original <- GHC.getInteractiveDynFlags
    Catch.bracket_ (GHC.setInteractiveDynFlags (GHC.xopt_set original LangExt.MonomorphismRestriction)) (GHC.setInteractiveDynFlags original) action

data Place = Pure | InIO | InHost
    deriving (Eq)

plan :: TH.Name -> GHC.GhciLStmt GHC.GhcPs -> GHC.Ghc (Maybe GHC.Type, GHC.GhciLStmt GHC.GhcPs)
plan hostMonad (GHC.L location parsed) = case parsed of
    GHC.BodyStmt _ expression _ _ -> do
        (place, result) <- shapeOf hostMonad <$> typeOfExpression expression
        pure (Just result, GHC.L location (bindIt hostMonad place expression))
    GHC.BindStmt extension pattern_ expression -> do
        (place, _) <- shapeOf hostMonad <$> typeOfExpression expression
        pure (Nothing, GHC.L location (GHC.BindStmt extension pattern_ (inPlace hostMonad place expression)))
    _ -> pure (Nothing, GHC.L location parsed)

shapeOf :: TH.Name -> GHC.Type -> (Place, GHC.Type)
shapeOf hostMonad expressionType = case GHC.splitTyConApp_maybe tau of
    Just (tyCon, [result])
        | Bridge.isNamed ''IO (GHC.tyConName tyCon) -> (InIO, result)
        | Bridge.isNamed hostMonad (GHC.tyConName tyCon) -> (InHost, result)
    _
        | Just (monad, result) <- GHC.splitAppTy_maybe tau, GHC.isTyVarTy monad -> (InHost, result)
        | GHC.isTyVarTy tau, any isShell theta -> (InHost, tau)
        | otherwise -> (Pure, tau)
  where
    (_, theta, tau) = GHC.tcSplitSigmaTy expressionType
    isShell predicate = maybe False (Bridge.isNamed ''Command.Shell . GHC.className . fst) (GHC.getClassPredTys_maybe predicate)

typeOfExpression :: GHC.LHsExpr GHC.GhcPs -> GHC.Ghc GHC.Type
typeOfExpression expression = do
    hscEnv <- GHC.getSession
    MonadIO.liftIO $ GHC.runInteractiveHsc hscEnv do
        interactive <- GHC.getHscEnv
        GHC.ioMsgMaybe (GHC.hoistTcRnMessage (GHC.tcRnExpr interactive GHC.TM_Inst expression))

inPlace :: TH.Name -> Place -> GHC.LHsExpr GHC.GhcPs -> GHC.LHsExpr GHC.GhcPs
inPlace hostMonad InHost expression = GHC.nlHsApp runWithAtHost expression
  where
    runWithAtHost = GHC.noLocA (GHC.HsAppType GHC.noAnn (GHC.nlHsVar (Bridge.original 'Bridge.runWith)) (GHC.HsWC GHC.noExtField (GHC.nlHsTyVar GHC.NotPromoted (Bridge.original hostMonad))))
inPlace _ _ expression = expression

bindIt :: TH.Name -> Place -> GHC.LHsExpr GHC.GhcPs -> GHC.GhciStmt GHC.GhcPs
bindIt _ Pure expression = letBind Bridge.value expression
bindIt hostMonad place expression = GHC.mkPsBindStmt GHC.noAnn (GHC.nlVarPat Bridge.it) (inPlace hostMonad place expression)

-- A @let@ of @it@ itself would be recursive where the expression uses the @it@ before it.
valueAsIt :: GHC.HscEnv -> GHC.Id -> IO GHC.Id
valueAsIt hscEnv identifier
    | GHC.nameOccName name == GHC.rdrNameOcc Bridge.value = GHC.setIdName identifier <$> GHC.lookupNameCache (GHC.hsc_NC hscEnv) (GHC.nameModule name) (GHC.rdrNameOcc Bridge.it)
    | otherwise = pure identifier
  where
    name = GHC.getName identifier

letBind :: GHC.RdrName -> GHC.LHsExpr GHC.GhcPs -> GHC.GhciStmt GHC.GhcPs
letBind name expression =
    GHC.mkLetStmt
        GHC.noAnn
        (GHC.HsValBinds GHC.noAnn (GHC.ValBinds GHC.NoAnnSortKey [GHC.mkHsVarBind GHC.noSrcSpan name expression] []))

data Compiled = Compiled {ids :: [GHC.Id], value :: GHC.ForeignHValue, interpreter :: GHC.Interp, options :: GHC.EvalOpts, context :: Session.Context, scope :: GHC.InteractiveContext}

compiled :: Host -> GHC.GhciLStmt GHC.GhcPs -> GHC.Ghc (Maybe Compiled)
compiled host parsed = do
    Native.forgetExpressions
    hscEnv <- GHC.getSession
    let interactive = GHC.hsc_IC hscEnv
        dynFlags = GHC.ic_dflags interactive `GHC.wopt_unset` GHC.Opt_WarnUnusedLocalBinds
        compile = if Native.hasLoop parsed then Native.statement else GHC.hscParsedStmt . GHC.mkInteractiveHscEnv
    MonadIO.liftIO (compile hscEnv{GHC.hsc_IC = interactive{GHC.ic_dflags = dynFlags}} parsed) >>= \case
        Nothing -> pure Nothing
        Just (bound, value, fixities) -> do
            ids <- MonadIO.liftIO (traverse (valueAsIt hscEnv) bound)
            -- A module number of its own, so that statements that run at once never make the same name.
            GHC.modifySession \environment -> environment{GHC.hsc_IC = (GHC.hsc_IC environment){GHC.ic_fix_env = fixities, GHC.ic_mod_index = GHC.ic_mod_index (GHC.hsc_IC environment) + 1}}
            context <- MonadIO.liftIO host.context
            pure (Just Compiled{ids, value, interpreter = GHC.hscInterp hscEnv, options = GHC.initEvalOpts dynFlags False, context, scope = interactive})

evaluated :: Compiled -> IO [GHC.ForeignHValue]
evaluated Compiled{value, interpreter, options, context} = do
    inContext <- GHC.mkRemoteRef (Unsafe.unsafeCoerce (Session.withContext context . (`Exception.finally` (IO.hFlush IO.stdout >> IO.hFlush IO.stderr)) :: IO Exts.Any -> IO Exts.Any)) >>= GHC.mkFinalizedHValue interpreter
    GHC.evalStmt interpreter options (GHC.EvalApp (GHC.EvalThis inContext) (GHC.EvalThis value)) >>= \case
        GHC.EvalComplete _ (GHC.EvalSuccess values) -> pure values
        GHC.EvalComplete _ (GHC.EvalException exception) -> Exception.throwIO (GHC.fromSerializableException exception)
        GHC.EvalBreak{} -> Exception.throwIO (GHC.ProgramError "the statement stopped at a breakpoint")

-- Unlike GHCi, this doesn't improve the ids' types from their values (rttiEnvironment).
committed :: Compiled -> [GHC.ForeignHValue] -> GHC.Ghc [GHC.Name]
committed Compiled{ids, interpreter} values = do
    hscEnv <- GHC.getSession
    let names = map GHC.getName ids
    MonadIO.liftIO (GHC.extendLoadedEnv interpreter (zip names values))
    GHC.setSession hscEnv{GHC.hsc_IC = GHC.extendInteractiveContextWithIds (GHC.hsc_IC hscEnv) ids}
    pure names

boundValues :: (forall a. IO a -> IO a) -> [GHC.Id] -> GHC.Ghc [Bound]
boundValues interruptible ids = traverse bound [identifier | identifier <- ids, nameText (GHC.getName identifier) /= "it", not (GHC.isForAllTy (GHC.idType identifier))]
  where
    bound identifier = do
        serialised <- interruptible . Maybe.fromMaybe (pure Bridge.Unserialisable) <$> compiling captured
        pure Bound{name, serialised, derivedly = whileBound Nothing derivedly, glimpsed = whileBound (pure Nothing) (Maybe.fromMaybe (pure Nothing) <$> compiling (GHC.nlHsApp (GHC.nlHsVar (Bridge.original 'Bridge.glimpsed)) variable))}
      where
        name = nameText (GHC.getName identifier)
        derivedly =
            Deriving.lacking (GHC.idType identifier) >>= \case
                [] -> pure Nothing
                types -> fmap (\action -> (interruptible action, Part.byOrigin (map GHC.getName types))) <$> Deriving.derived types (compiling captured)
        whileBound :: a -> GHC.Ghc a -> GHC.Ghc a
        whileBound otherwise' action = do
            now <- GHC.ic_gre_cache . GHC.hsc_IC <$> GHC.getSession
            if any ((== GHC.getName identifier) . GHC.greName) (GHC.globalRdrEnvElts (GHC.igre_prompt_env now)) then action else pure otherwise'
        variable = GHC.nlHsVar (GHC.mkRdrUnqual (GHC.mkVarOcc (Text.unpack name)))
        captured = GHC.nlHsApp (GHC.nlHsApp (GHC.nlHsVar (Bridge.original 'Bridge.captured)) (GHC.nlHsLit (GHC.mkHsString (Text.unpack name)))) variable
    compiling :: GHC.LHsExpr GHC.GhcPs -> GHC.Ghc (Maybe (IO a))
    compiling expression = either (\(_ :: GHC.SourceError) -> Nothing) (Just . Unsafe.unsafeCoerce) <$> Catch.try (GHC.compileParsedExpr expression)

showIt :: Maybe (Display.Display -> IO ()) -> GHC.Type -> GHC.Ghc (IO (Maybe Display.Display))
showIt early itType
    | GHC.isUnitTy itType = nothingShown
    | otherwise =
        Catch.try (displayWith 'Display.toDisplay) >>= \case
            Right shown -> pure shown
            Left (_ :: GHC.SourceError)
                | any (Bridge.isNamed ''Display.Display . GHC.tyConName) (GHC.nonDetEltsUniqSet (GHC.tyConsOfType itType)) -> pure (pure (Just (Display.Plain "a value that holds a Display but has no ToDisplay instance")))
                | otherwise -> Catch.try (displayWith 'Bridge.shownBy) >>= either (\(_ :: GHC.SourceError) -> pure . Just . Display.Plain . Message.notShown <$> Types.render (GHC.ppr itType)) pure
  where
    displayWith function = do
        shown <- GHC.compileParsedExpr (GHC.nlHsApp (GHC.nlHsVar (Bridge.original function)) (GHC.nlHsVar Bridge.it))
        pure do
            Unsafe.unsafeCoerce shown >>= \case
                Display.Stack parts | Just take' <- early -> asTheyCome take' parts
                display -> (if display == Display.Plain "" then Nothing else Just display) <$ made display
    made display = Exception.evaluate (Text.length (Display.plain display))
    -- of a stack that takes long to make, those parts that are made by then are shown each time, and the last of them are the value; a sink may have only text, so those from a picture on are
    asTheyCome take' parts = do
        begun <- Clock.getMonotonicTime
        let go before = \case
                parts'@(part : _) | hasPicture part -> let whole = Display.Stack (reverse before <> parts') in Just whole <$ made whole
                part : rest -> do
                    _ <- made part
                    now <- Clock.getMonotonicTime
                    if now < begun + 0.3 || null rest then go (part : before) rest else take' (Display.Stack (reverse (part : before))) >> asTheyCome take' rest
                [] -> pure (Just (Display.Stack (reverse before)))
        go [] parts
    hasPicture = \case
        Display.Picture{} -> True
        Display.Stack parts -> any hasPicture parts
        Display.Table rows -> any (any hasPicture) rows
        _ -> False

nameText :: GHC.Name -> Text.Text
nameText = Text.pack . GHC.getOccString
