-- | The imports of the session's scope.
module Replumb.Internal.REPL.Imports (
    setImports,
    withImports,
    withQualified,
    hiddenModules,
    withOriginals,
    addOriginals,
    changingPrompt,
    including,
    importsAny,
) where

import Control.Monad.Catch qualified as Catch
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import GHC qualified
import GHC.Data.Bag qualified as GHC (unitBag)
import GHC.Driver.Env qualified as GHC (hsc_units)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Monad qualified as GHC (modifySession)
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..))
import GHC.Runtime.Eval.Types qualified as GHC (IcGlobalRdrEnv (..))
import GHC.Types.Name qualified as GHC (nameModule_maybe)
import GHC.Types.Name.Occurrence qualified as GHC (elemOccSet, mkOccSet)
import GHC.Types.Name.Reader qualified as GHC (GlobalRdrEltX (..), GlobalRdrEnv, ImpDeclSpec (..), ImpItemSpec (..), ImportSpec (..), emptyGlobalRdrEnv, extendGlobalRdrEnv, globalRdrEnvElts, greName, greOccName, mkGlobalRdrEnv)
import GHC.Types.TyThing qualified as GHC (tyThingLocalGREs)
import GHC.Unit.State qualified as GHC (LookupResult (..), lookupModuleWithSuggestions)
import GHC.Utils.Outputable qualified as GHC (showPprUnsafe)

-- | Sets the scope's imports, as 'GHC.setContext' does. The reader environment that 'GHC.setContext' builds looks up the 'GHC.GREInfo' of each name lazily in the session it is built in, which holds the reader environment before it: that one is taken out of the session first, or each context keeps every earlier one alive.
setImports :: [GHC.InteractiveImport] -> GHC.Ghc ()
setImports imports = do
    before <- GHC.getSession
    let interactive = GHC.hsc_IC before
    GHC.setSession before{GHC.hsc_IC = interactive{GHC.ic_gre_cache = (GHC.ic_gre_cache interactive){GHC.igre_env = GHC.emptyGlobalRdrEnv}}}
    GHC.setContext imports `Catch.onException` GHC.setSession before
    GHC.modifySession \env ->
        let context = GHC.hsc_IC env
            cache = GHC.ic_gre_cache context
         in env{GHC.hsc_IC = context{GHC.ic_gre_cache = cache{GHC.igre_env = preferringOwn (GHC.igre_env cache)}}}

-- | "Replumb.Prelude" stands in for the Prelude: a function of the Prelude's that an import brings as well, as "System.IO" does @putStrLn@, is only there qualified. For GHC the two are different functions, and the name alone would be ambiguous.
preferringOwn :: GHC.GlobalRdrEnv -> GHC.GlobalRdrEnv
preferringOwn environment
    | null standing = environment
    | otherwise = GHC.mkGlobalRdrEnv (map giveWay elements)
  where
    elements = GHC.globalRdrEnvElts environment
    own = GHC.mkOccSet [GHC.greOccName element | element <- elements, any (\spec -> isOf "Replumb.Prelude" spec && isUnqualified spec) (GHC.gre_imp element)]
    standing = filter givesWay elements
    givesWay element = GHC.elemOccSet (GHC.greOccName element) own && any (isOf "Prelude") (GHC.gre_imp element) && not (any (isOf "Replumb.Prelude") (GHC.gre_imp element)) && any isUnqualified (GHC.gre_imp element)
    giveWay element
        | givesWay element = element{GHC.gre_imp = fmap (\spec -> spec{GHC.is_decl = (GHC.is_decl spec){GHC.is_qual = True}}) (GHC.gre_imp element)}
        | otherwise = element
    isOf name = (== name) . GHC.moduleNameString . GHC.moduleName . GHC.is_mod . GHC.is_decl
    isUnqualified = not . GHC.is_qual . GHC.is_decl

-- | Runs the action with the imports added to the scope's, which are as they were after. With none to add, the scope's are left alone.
withImports :: [GHC.InteractiveImport] -> GHC.Ghc a -> GHC.Ghc a
withImports added action = case added of
    [] -> action
    _ -> do
        imports <- GHC.getContext
        setImports (imports <> added)
        action `Catch.finally` setImports imports

-- | Runs the action with the modules imported qualified, those whose names the scope doesn't already qualify names with.
withQualified :: [Text.Text] -> GHC.Ghc a -> GHC.Ghc a
withQualified modules action = do
    imports <- GHC.getContext
    withImports [qualified name | name <- modules, not (any (qualifiesWith name) imports)] action
  where
    qualified name = GHC.IIDecl (GHC.simpleImportDecl (GHC.mkModuleName (Text.unpack name))){GHC.ideclQualified = GHC.QualifiedPre}
    qualifiesWith name = \case
        GHC.IIDecl declaration ->
            Text.unpack name == GHC.moduleNameString (GHC.unLoc (GHC.ideclName declaration))
                && maybe True ((== Text.unpack name) . GHC.moduleNameString . GHC.unLoc) (GHC.ideclAs declaration)
                && Maybe.isNothing (GHC.ideclImportList declaration)
        GHC.IIModule _ -> False

-- | The modules of this name that no code can import, as a package keeps them to itself.
hiddenModules :: Text.Text -> GHC.Ghc [GHC.Module]
hiddenModules name = do
    session <- GHC.getSession
    pure case GHC.lookupModuleWithSuggestions (GHC.hsc_units session) (GHC.mkModuleName (Text.unpack name)) GHC.NoPkgQual of
        GHC.LookupHidden packages modules -> map fst (modules <> packages)
        _ -> []

-- | Runs the action with these types of hidden modules in scope, as 'addOriginals' puts them there.
withOriginals :: [GHC.TyThing] -> GHC.Ghc a -> GHC.Ghc a
withOriginals things action
    | null things = action
    | otherwise = (addOriginals things >> action) `Catch.finally` changingPrompt (GHC.mkGlobalRdrEnv . filter ((`notElem` map (GHC.nameModule_maybe . GHC.getName) things) . GHC.nameModule_maybe . GHC.greName) . GHC.globalRdrEnvElts)

-- | Puts the types into the scope with their constructors and fields, qualified by the modules that define them, which no import need reach.
addOriginals :: [GHC.TyThing] -> GHC.Ghc ()
addOriginals things = changingPrompt \prompt -> foldl' GHC.extendGlobalRdrEnv prompt (concatMap elements things)
  where
    elements thing = [found{GHC.gre_lcl = False, GHC.gre_imp = GHC.unitBag (imported (GHC.nameModule (GHC.getName thing)))} | found <- GHC.tyThingLocalGREs thing]
    imported module_ = GHC.ImpSpec{GHC.is_decl = GHC.ImpDeclSpec{GHC.is_mod = module_, GHC.is_as = GHC.moduleName module_, GHC.is_pkg_qual = GHC.NoPkgQual, GHC.is_qual = True, GHC.is_dloc = GHC.noSrcSpan, GHC.is_isboot = GHC.NotBoot}, GHC.is_item = GHC.ImpAll}

-- | Changes the environment of what input has bound, which hides the imports.
changingPrompt :: (GHC.GlobalRdrEnv -> GHC.GlobalRdrEnv) -> GHC.Ghc ()
changingPrompt change = do
    GHC.modifySession \env ->
        let context = GHC.hsc_IC env
            cache = GHC.ic_gre_cache context
         in env{GHC.hsc_IC = context{GHC.ic_gre_cache = cache{GHC.igre_prompt_env = change (GHC.igre_prompt_env cache)}}}
    GHC.getContext >>= setImports

-- | The imports with the declaration first, and without those that it subsumes, as GHCi's prompt has them: one of the same module and alias, which imports no more than it does, or all where the declaration hides something. "Data.Text.IO" takes the place of "Replumb.Text.IO", whose names would be ambiguous beside its.
including :: GHC.ImportDecl GHC.GhcPs -> [GHC.InteractiveImport] -> [GHC.InteractiveImport]
including declaration imports = GHC.IIDecl declaration : filter (not . subsumed) imports
  where
    subsumed = \case
        GHC.IIDecl earlier ->
            GHC.showPprUnsafe earlier == GHC.showPprUnsafe declaration
                || ( moduleOf earlier == moduleOf declaration
                        && aliasOf earlier == aliasOf declaration
                        && (Maybe.isNothing (GHC.ideclImportList declaration) || isHiding declaration && Maybe.isNothing (GHC.ideclImportList earlier))
                        && (GHC.ideclQualified declaration == GHC.NotQualified || GHC.ideclQualified earlier /= GHC.NotQualified)
                   )
        GHC.IIModule _ -> False
    isHiding imported = case GHC.ideclImportList imported of
        Just (GHC.EverythingBut, _) -> True
        _ -> False
    moduleOf imported = case GHC.moduleNameString (GHC.unLoc (GHC.ideclName imported)) of
        "Replumb.Text.IO" -> "Data.Text.IO"
        name -> name
    aliasOf = fmap GHC.unLoc . GHC.ideclAs

-- | Whether the import is of one of the modules.
importsAny :: [Text.Text] -> GHC.InteractiveImport -> Bool
importsAny modules = \case
    GHC.IIDecl declaration -> Text.pack (GHC.moduleNameString (GHC.unLoc (GHC.ideclName declaration))) `elem` modules
    GHC.IIModule _ -> False
