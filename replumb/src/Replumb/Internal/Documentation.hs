-- | What GHC's interfaces say of a module's exports, in the order of its export list, and of the declaration and documentation of a thing.
module Replumb.Internal.Documentation (
    exportsOfInterface,
    headerOf,
    interfaceOf,
    Instances (..),
    describe,
    instancesOf,
    namespaceOfThing,
    locationOfThing,
    prose,
) where

import Control.Exception qualified as Exception
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Core.ConLike qualified as GHC (ConLike (..))
import GHC.Core.DataCon qualified as GHC (dataConDisplayType)
import GHC.CoreToIface qualified as GHC (toIfaceType)
import GHC.Data.FastString qualified as GHC (unpackFS)
import GHC.Data.Maybe qualified as MaybeErr (MaybeErr (..))
import GHC.Driver.Env qualified as GHC (HscEnv (..))
import GHC.Driver.Session qualified as GHC (xopt)
import GHC.Iface.Decl qualified as GHC (tyThingToIfaceDecl)
import GHC.Iface.Load qualified as GHC (readIface)
import GHC.Iface.Syntax qualified as GHC (IfaceAT (..), IfaceClassBody (..), IfaceClassOp (..), IfaceConDecl (..), IfaceConDecls (..), IfaceDecl (..), IfaceSrcBang (..), pprIfaceDecl, showToHeader)
import GHC.Iface.Type qualified as GHC (IfaceType, ShowForAllFlag (..), ifLclNameFS, pprIfaceContextArr, pprIfaceSigmaType, pprIfaceType, pprParendIfaceType)
import GHC.LanguageExtensions.Type qualified as GHC (Extension (..))
import GHC.Types.Avail qualified as GHC (AvailInfo (..), DetOrdAvails (..))
import GHC.Types.FieldLabel qualified as GHC (FieldLabel (..), flLabel)
import GHC.Types.Name qualified as GHC (getOccString, nameModule_maybe, pprInfixName, pprPrefixName)
import GHC.Types.TyThing qualified as GHC (tyThingParent_maybe)
import GHC.Types.Unique.Map qualified as GHC (lookupUniqMap)
import GHC.Unit.Finder qualified as GHC (findImportedModule)
import GHC.Unit.Finder.Types qualified as GHC (FindResult (..))
import GHC.Unit.Types qualified as GHC (isInteractiveModule)
import GHC.Utils.Outputable qualified as GHC (Depth (..), SDoc, SDocContext (..), defaultSDocContext, mkUserStyle, neverQualify, renderWithContext)
import Language.Haskell.Syntax.Basic qualified as GHC (FieldLabelString (..))
import Replumb.Documentation (Documentation (..), Location (..), What (..))
import Replumb.Haskell (Name (..), Namespace (..), TypeExpression (..))
import Replumb.Internal.Completion.Haddock qualified as Haddock
import Replumb.Internal.REPL.Docs qualified as Docs
import Replumb.Internal.Search.Interface qualified as Interface

data Origin = Origin
    { declarations :: Map.Map GHC.Name GHC.IfaceDecl
    , docs :: Maybe GHC.Docs
    }

data Alternative = Alternative
    { documentation :: Text
    , text :: Text
    , fields :: [(Text, Text)]
    }

-- | What a module exports, in the order of its export list (of its declarations if it has none), each as its documentation: a value's signature, or the head of a type's or class's declaration, with its doc comment.
exportsOfInterface :: GHC.ModIface -> GHC.Ghc [Documentation]
exportsOfInterface iface = do
    let origin = originOf iface
        avails = case GHC.mi_docs iface of
            Just docs | not (null (GHC.docs_structure docs)) -> concatMap exported (GHC.docs_structure docs)
            _ -> GHC.mi_exports iface
        exported = \case
            GHC.DsiExports (GHC.DetOrdAvails found) -> found
            GHC.DsiModExport _ (GHC.DetOrdAvails found) -> found
            _ -> []
        names = List.nub [case avail of GHC.Avail name -> name; GHC.AvailTC parent _ -> parent | avail <- avails]
    Maybe.catMaybes <$> traverse (\name -> declarationOf origin name >>= traverse (exportOf origin name)) names

exportOf :: Origin -> GHC.Name -> GHC.IfaceDecl -> GHC.Ghc Documentation
exportOf origin name decl = do
    own <- documentationOf origin name
    pure
        Documentation
            { what = case decl of
                GHC.IfaceId{} -> Function
                GHC.IfaceClass{} -> Class
                _ -> Type
            , name = Name (Just (case decl of GHC.IfaceId{} -> Values; _ -> Types)) (Text.pack (GHC.getOccString name))
            , location = Nothing
            , declaration = case decl of
                GHC.IfaceId{ifName, ifType} -> signature ifName ifType
                _ -> header decl
            , comment = own
            , instances = []
            , exports = []
            , modules = []
            }

-- | A module's header, without the fields that haddock lifts out of it, as plain prose.
headerOf :: GHC.ModIface -> Maybe Text
headerOf iface = headerText <$> (GHC.mi_docs iface >>= GHC.docs_mod_hdr)

-- | The interface of a module that the session can see.
interfaceOf :: GHC.Module -> GHC.Ghc GHC.ModIface
interfaceOf module_ = do
    session <- GHC.getSession
    fromSession <- GHC.getModuleInfo module_
    MonadIO.liftIO do
        GHC.findImportedModule session (GHC.moduleName module_) GHC.NoPkgQual >>= \case
            GHC.Found location _ ->
                GHC.readIface session.hsc_dflags session.hsc_NC module_ (GHC.ml_hi_file location) >>= \case
                    MaybeErr.Succeeded iface -> pure iface
                    MaybeErr.Failed _ -> maybe (Exception.throwIO (GHC.ProgramError ("the interface file " <> GHC.ml_hi_file location <> " can't be read"))) pure (fromSession >>= GHC.modInfoIface)
            _ -> Exception.throwIO (GHC.ProgramError ("no interface file for " <> GHC.moduleNameString (GHC.moduleName module_)))

originOf :: GHC.ModIface -> Origin
originOf iface = Origin{declarations = Map.fromList [(GHC.ifName decl, decl) | (_, decl) <- GHC.mi_decls iface], docs = GHC.mi_docs iface}

-- | Which instances are listed: those whose classes and types are all in scope, as GHCi's @:info@ lists, or every one that the session knows, as @:info!@ does.
data Instances = InScope | Every
    deriving (Eq)

-- | What a thing is, as the source of its signature or declaration with its documentation apart, and the instances of a type or class that the session knows.
describe :: Instances -> GHC.TyThing -> GHC.Ghc Documentation
describe which thing = do
    linear <- GHC.xopt GHC.LinearTypes <$> GHC.getInteractiveDynFlags
    let name = GHC.getName thing
        origin = Origin{declarations = Map.empty, docs = Nothing}
        owner = GHC.tyThingParent_maybe thing
    (own, declaration) <- case thing of
        GHC.AConLike (GHC.RealDataCon constructor) -> (,[signature name (GHC.toIfaceType (GHC.dataConDisplayType linear constructor))]) <$> documentationOf origin name
        _ -> declare origin (GHC.tyThingToIfaceDecl False thing)
    instances <- case thing of
        GHC.ATyCon _ -> instancesOf which name
        _ -> pure []
    pure
        Documentation
            { what = case thing of
                GHC.ATyCon tyCon | GHC.isClassTyCon tyCon -> Class
                GHC.ATyCon _ -> Type
                GHC.AConLike _ -> Constructor
                _ -> case owner of
                    Just (GHC.ATyCon tyCon) | GHC.isClassTyCon tyCon -> Method
                    Just _ -> Field
                    Nothing -> Function
            , name = Name (Just (namespaceOfThing thing)) (Text.pack (GHC.getOccString name))
            , location = locationOfThing thing
            , declaration = Text.unlines declaration
            , comment = own
            , instances = map TypeExpression instances
            , exports = []
            , modules = []
            }

-- | Values or types, as the namespace of what the thing is.
namespaceOfThing :: GHC.TyThing -> Namespace
namespaceOfThing = \case
    GHC.ATyCon _ -> Types
    _ -> Values

-- | The module that defines the thing, and the class or type that it is a method, field or constructor of; none for what the session itself defined.
locationOfThing :: GHC.TyThing -> Maybe Location
locationOfThing thing = case GHC.nameModule_maybe (GHC.getName thing) of
    Just module_ | not (GHC.isInteractiveModule module_) -> Just Location{module_ = Name (Just Modules) (Text.pack (GHC.moduleNameString (GHC.moduleName module_))), owner = (\parent -> Name (Just (namespaceOfThing parent)) (Text.pack (GHC.getOccString (GHC.getName parent)))) <$> GHC.tyThingParent_maybe thing}
    _ -> Nothing

-- | The instances of a class or for a type that the session knows, as their types.
instancesOf :: Instances -> GHC.Name -> GHC.Ghc [Text]
instancesOf which name = do
    (classInstances, familyInstances) <- maybe ([], []) (\(_, _, classes, families, _) -> (classes, families)) <$> GHC.getInfo (which == Every) name
    pure (Set.toAscList (Set.fromList (map (\inst -> sigma (GHC.toIfaceType (GHC.idType (GHC.instanceDFunId inst)))) classInstances <> map (oneLine . render . GHC.pprFamInst) familyInstances)))

declarationOf :: Origin -> GHC.Name -> GHC.Ghc (Maybe GHC.IfaceDecl)
declarationOf origin name = case Map.lookup name origin.declarations of
    Just decl -> pure (Just decl)
    Nothing -> either (const Nothing) (fmap (\thing -> GHC.tyThingToIfaceDecl False (Maybe.fromMaybe thing (GHC.tyThingParent_maybe thing)))) <$> Catch.try @_ @Exception.SomeException (GHC.lookupName name)

documentationOf :: Origin -> GHC.Name -> GHC.Ghc Text
documentationOf origin name = case origin.docs >>= \docs -> GHC.lookupUniqMap (GHC.docs_decls docs) name of
    Just found -> pure (prose found)
    Nothing -> either (const "") (either (const "") (prose . concat)) <$> Catch.try @_ @Exception.SomeException (Docs.docsOf name)

declare :: Origin -> GHC.IfaceDecl -> GHC.Ghc (Text, [Text])
declare origin decl = do
    own <- documentationOf origin (GHC.ifName decl)
    body <- case decl of
        GHC.IfaceId{ifName, ifType} -> pure [signature ifName ifType]
        GHC.IfaceData{} -> dataDeclaration origin decl
        GHC.IfaceClass{} -> classDeclaration origin decl
        _ -> pure [header decl]
    pure (own, body)

dataDeclaration :: Origin -> GHC.IfaceDecl -> GHC.Ghc [Text]
dataDeclaration origin decl@GHC.IfaceData{ifName, ifBinders, ifCons} = do
    let shown = case ifCons of
            GHC.IfAbstractTyCon -> []
            GHC.IfDataTyCon _ constructors -> constructors
            GHC.IfNewTyCon constructor -> [constructor]
        refined = any (\con -> not (null (GHC.ifConExTCvs con) && null (GHC.ifConEqSpec con) && null (GHC.ifConCtxt con))) shown
        result con = Text.unwords (render (GHC.pprPrefixName ifName) : [maybe name (render . GHC.pprParendIfaceType) (lookup name [(Text.pack (GHC.unpackFS (GHC.ifLclNameFS variable)), ty) | (variable, ty) <- GHC.ifConEqSpec con]) | name <- Interface.binderNames ifBinders])
    constructors <- traverse (constructorOf origin result refined) shown
    pure (layout (header decl) refined constructors)
dataDeclaration _ decl = pure [header decl]

constructorOf :: Origin -> (GHC.IfaceConDecl -> Text) -> Bool -> GHC.IfaceConDecl -> GHC.Ghc Alternative
constructorOf origin result refined con = do
    own <- documentationOf origin (GHC.ifConName con)
    fields <- traverse (\field -> (GHC.flLabel field,) <$> documentationOf origin (GHC.flSelector field)) (GHC.ifConFields con)
    let arguments = zipWith argument (map snd (GHC.ifConArgTys con)) (GHC.ifConSrcStricts con <> repeat (GHC.IfSrcBang GHC.NoSrcUnpack GHC.NoSrcStrict))
        argument ty (GHC.IfSrcBang _ strictness) = (if strictness == GHC.SrcStrict then "!" else "") <> render (GHC.pprParendIfaceType ty)
        name = render (GHC.pprPrefixName (GHC.ifConName con))
        context = render (GHC.pprIfaceContextArr (GHC.ifConCtxt con))
    pure
        if
            | refined -> Alternative{documentation = own, text = Text.unwords (filter (not . Text.null) [name, "::", context]) <> " " <> Text.intercalate " -> " (arguments <> [result con]), fields = []}
            | not (null fields) -> Alternative{documentation = own, text = name, fields = [(Text.pack (GHC.unpackFS (GHC.field_label label)) <> " :: " <> render (GHC.pprIfaceType ty), doc) | ((label, doc), (_, ty)) <- zip fields (GHC.ifConArgTys con)]}
            | GHC.ifConInfix con, [left, right] <- arguments -> Alternative{documentation = own, text = Text.unwords [left, render (GHC.pprInfixName (GHC.ifConName con)), right], fields = []}
            | otherwise -> Alternative{documentation = own, text = Text.unwords (name : arguments), fields = []}

layout :: Text -> Bool -> [Alternative] -> [Text]
layout declaration refined constructors
    | null constructors = [declaration]
    | refined = (declaration <> " where") : concatMap (\con -> indent (con.text : comment "^" con.documentation)) constructors
    | not documented, Text.length inline <= 100 = [inline]
    | otherwise = declaration : concat (zipWith (\mark con -> indent (spread mark con)) ("= " : repeat "| ") constructors)
  where
    documented = any (\con -> not (Text.null con.documentation) || any (not . Text.null . snd) con.fields) constructors
    inline = declaration <> " = " <> Text.intercalate " | " (map written constructors)
    written con = if null con.fields then con.text else con.text <> " { " <> Text.intercalate ", " (map fst con.fields) <> " }"
    spread mark con = (mark <> con.text) : comment "^" con.documentation <> if null con.fields then [] else indent (concat (zipWith (\open (field, doc) -> (open <> field) : comment "^" doc) ("{ " : repeat ", ") con.fields) <> ["}"])

classDeclaration :: Origin -> GHC.IfaceDecl -> GHC.Ghc [Text]
classDeclaration origin decl@GHC.IfaceClass{ifBody} = do
    let (methods, associated) = case ifBody of
            GHC.IfConcreteClass{ifSigs, ifATs} -> (ifSigs, [at | GHC.IfaceAT at _ <- ifATs])
            GHC.IfAbstractClass -> ([], [])
    members <- traverse (\(GHC.IfaceClassOp name ty _) -> (\own -> comment "|" own <> [signature name ty]) <$> documentationOf origin name) methods
    pure ((header decl <> if null members && null associated then "" else " where") : indent (map header associated <> concat members))
classDeclaration _ decl = pure [header decl]

header :: GHC.IfaceDecl -> Text
header = foldl (\text suffix -> Maybe.fromMaybe text (Text.stripSuffix suffix text)) <$> mainLine . render . GHC.pprIfaceDecl GHC.showToHeader <*> pure [" ...", " =", " where"]
  where
    mainLine = Text.stripEnd . lastLine . Text.unlines . filter (not . Text.isPrefixOf " ") . Text.lines

signature :: GHC.Name -> GHC.IfaceType -> Text
signature name ty = render (GHC.pprPrefixName name) <> " :: " <> sigma ty

sigma :: GHC.IfaceType -> Text
sigma = oneLine . render . GHC.pprIfaceSigmaType GHC.ShowForAllWhen

render :: GHC.SDoc -> Text
render = Text.pack . GHC.renderWithContext GHC.defaultSDocContext{GHC.sdocStyle = GHC.mkUserStyle GHC.neverQualify GHC.AllTheWay, GHC.sdocLineLength = 100000}

oneLine :: Text -> Text
oneLine = Text.unwords . Text.words

lastLine :: Text -> Text
lastLine = Maybe.fromMaybe "" . Maybe.listToMaybe . reverse . filter (not . Text.null . Text.strip) . Text.lines

indent :: [Text] -> [Text]
indent = map (\line -> if Text.null line then line else "    " <> line)

comment :: Text -> Text -> [Text]
comment marker documentation = case Text.lines documentation of
    [] -> []
    first : rest -> ("-- " <> marker <> " " <> first) : map (\line -> if Text.null line then "--" else "-- " <> line) rest

-- | The documentation of declarations as plain prose: its markup dropped, its code lines kept, its indentation gone.
prose :: [GHC.HsDoc GHC.GhcRn] -> Text
prose = tidy . Text.pack . Haddock.plain . GHC.renderHsDocStrings . map GHC.hsDocString

headerText :: GHC.HsDoc GHC.GhcRn -> Text
headerText doc = tidy (Text.pack (Haddock.plain (Haddock.withoutFields (GHC.renderHsDocStrings [GHC.hsDocString doc]))))

tidy :: Text -> Text
tidy text = Text.intercalate "\n" (map (Text.stripEnd . Text.drop common) kept)
  where
    kept = List.dropWhileEnd blank (dropWhile blank (Text.lines text))
    blank = Text.null . Text.strip
    common = foldr (min . Text.length . Text.takeWhile (== ' ')) maxBound (filter (not . blank) kept)
