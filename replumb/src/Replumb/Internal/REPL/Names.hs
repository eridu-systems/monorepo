-- | What a 'Name' stands for in the session, and the answers that follow from it: where it is defined, what a module exports and has below it, and its documentation. A name is looked up as code looks it up: a module before a value or a type and a module that is visible but not imported by what it qualifies a name with.
module Replumb.Internal.REPL.Names (
    locationOf,
    exportsOf,
    modulesUnder,
    docOf,
    documentationOf,
    bindings,
    unscope,
    imports,
) where

import Control.Monad qualified as Monad
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Core.ConLike qualified as GHC (ConLike (..))
import GHC.Driver.Env qualified as GHC (hscInterp)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Main qualified as GHC (hscParseIdentifier)
import GHC.Linker.Loader qualified as GHC (deleteFromLoadedEnv)
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..), icReaderEnv)
import GHC.Runtime.Eval.Types qualified as GHC (IcGlobalRdrEnv (..))
import GHC.Types.Name qualified as GHC (getOccString, nameModule_maybe)
import GHC.Types.Name.Occurrence qualified as GHC (occNameString)
import GHC.Types.Name.Reader qualified as GHC (globalRdrEnvElts, greName, greOccName, mkGlobalRdrEnv)
import GHC.Types.SourceError qualified as GHC (SourceError)
import Replumb.Documentation (Documentation (..), Location (..), What (..))
import Replumb.Haskell (Name (..), Namespace (..))
import Replumb.Internal.Documentation qualified as Documentation
import Replumb.Internal.REPL.Docs qualified as Docs
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.REPL.Failure qualified as REPLFailure

data Resolved
    = AModule GHC.ModIface Text [Name]
    | APrefix Text [Name]
    | Things [GHC.TyThing]

resolve :: Name -> GHC.Ghc Resolved
resolve Name{namespace, text} = do
    visible <- Unimported.visibleModules
    let below = [Name (Just Modules) module_ | module_ <- Set.toAscList visible, (text <> ".") `Text.isPrefixOf` module_]
        wantsModule = namespace `elem` [Nothing, Just Modules]
    if
        | wantsModule && text `Set.member` visible -> (\iface -> AModule iface text below) <$> (GHC.findQualifiedModule GHC.NoPkgQual (GHC.mkModuleName (Text.unpack text)) >>= Documentation.interfaceOf)
        | namespace == Just Modules -> pure (APrefix text below)
        | otherwise ->
            Catch.try (things namespace text) >>= \case
                Right found -> pure (Things found)
                Left (unknown :: GHC.SourceError)
                    | not (null below) -> pure (APrefix text below)
                    | otherwise ->
                        (if Text.null qualifier then thingsQualified namespace text else hiddenThings namespace qualifier unqualified) >>= \case
                            found@(_ : _) -> pure (Things found)
                            []
                                | Text.null qualifier || Text.null unqualified -> Catch.throwM unknown
                                | qualifier `Set.member` visible -> Catch.throwM (REPLFailure.NotExported qualifier unqualified)
                                | otherwise -> Catch.throwM (REPLFailure.NoSuchModule qualifier unqualified)
  where
    qualifier = Text.dropEnd 1 dotted
    (dotted, unqualified) = Text.breakOnEnd "." text

things :: Maybe Namespace -> Text -> GHC.Ghc [GHC.TyThing]
things namespace text = do
    session <- GHC.getSession
    name <- MonadIO.liftIO (GHC.hscParseIdentifier session (Text.unpack text))
    Unimported.importingQualifiers name (GHC.parseName (Text.unpack text) >>= thingsNamed namespace . Foldable.toList)

thingsNamed :: Maybe Namespace -> [GHC.Name] -> GHC.Ghc [GHC.TyThing]
thingsNamed namespace names = filter wanted . Maybe.catMaybes <$> traverse GHC.lookupName (List.nub names)
  where
    wanted thing = maybe True (== Documentation.namespaceOfThing thing) namespace

-- | What the scope has only qualified by that name, if it is all of one module.
thingsQualified :: Maybe Namespace -> Text -> GHC.Ghc [GHC.TyThing]
thingsQualified namespace text = do
    elements <- GHC.globalRdrEnvElts . GHC.icReaderEnv . GHC.hsc_IC <$> GHC.getSession
    found <- thingsNamed namespace [GHC.greName element | element <- elements, Text.pack (GHC.occNameString (GHC.greOccName element)) == text]
    pure (if length (List.nub (map (GHC.nameModule_maybe . GHC.getName) found)) == 1 then found else [])

-- | What the module that no code can import defines by that name, as a quoted name (@''Type@) says where it is defined.
hiddenThings :: Maybe Namespace -> Text -> Text -> GHC.Ghc [GHC.TyThing]
hiddenThings namespace qualifier name = do
    modules <- Imports.hiddenModules qualifier
    concat <$> traverse definedIn modules
  where
    definedIn module_ =
        GHC.getModuleInfo module_ >>= \case
            Nothing -> pure []
            Just info -> thingsNamed namespace [exported | exported <- GHC.modInfoExports info, Text.pack (GHC.getOccString exported) == name]

qualifiedName :: GHC.TyThing -> Text
qualifiedName thing = maybe "" (\module_ -> Text.pack (GHC.moduleNameString (GHC.moduleName module_)) <> ".") (GHC.nameModule_maybe (GHC.getName thing)) <> Text.pack (GHC.getOccString (GHC.getName thing))

parentOf :: Text -> Maybe Location
parentOf module_ = case Text.dropWhileEnd (/= '.') module_ of
    "" -> Nothing
    qualified -> Just Location{module_ = Name (Just Modules) (Text.dropEnd 1 qualified), owner = Nothing}

-- | Where the name is defined; a module is in its parent module. Several things of the name that are defined in different places are ambiguous.
locationOf :: Name -> GHC.Ghc (Maybe Location)
locationOf name =
    resolve name >>= \case
        AModule _ text _ -> pure (parentOf text)
        APrefix text _ -> pure (parentOf text)
        Things found -> case List.nub (map Documentation.locationOfThing found) of
            [only] -> pure only
            _ -> Catch.throwM (REPLFailure.AmbiguousName name.text [qualifiedName thing | thing <- found])

-- | What a module exports, in the order of its export list. Anything that isn't a module is refused.
exportsOf :: Name -> GHC.Ghc [Name]
exportsOf name =
    resolve name >>= \case
        AModule iface _ _ -> map (.name) <$> Documentation.exportsOfInterface iface
        other -> notAModule name other

-- | The modules the session can see below a module name, imported or not, from its packages: @Data@ gives @Data.Char@ and the rest, not @Database@. A prefix of module names is no module, and gives them too.
modulesUnder :: Name -> GHC.Ghc [Name]
modulesUnder name =
    resolve name >>= \case
        AModule _ _ below -> pure below
        APrefix _ below -> pure below
        other -> notAModule name other

notAModule :: Name -> Resolved -> GHC.Ghc a
notAModule name = \case
    Things found -> Catch.throwM (REPLFailure.NotAModule name.text (List.nub [if Documentation.namespaceOfThing thing == Types then "a type" else "a value" | thing <- found]))
    _ -> Catch.throwM (REPLFailure.NothingKnown name.text)

-- | What the name is, one answer for each thing that has it: a module's exports and the modules below it, a type's or class's declaration and instances, a value's signature, each with where it is defined and its documentation.
docOf :: Documentation.Instances -> Name -> GHC.Ghc [Documentation]
docOf which name =
    resolve name >>= \case
        AModule iface text below -> do
            exported <- Documentation.exportsOfInterface iface
            pure [Documentation{what = Module, name = Name (Just Modules) text, location = parentOf text, declaration = "module " <> text <> " where", comment = Maybe.fromMaybe "" (Documentation.headerOf iface), instances = [], exports = exported, modules = below}]
        APrefix text below -> pure [Documentation{what = Prefix, name = Name (Just Modules) text, location = parentOf text, declaration = "", comment = "", instances = [], exports = [], modules = below}]
        Things found -> traverse (Documentation.describe which) found

-- | The documentation of the name or, for a module, of its header, as plain prose, if it has any.
documentationOf :: Name -> GHC.Ghc (Maybe Text)
documentationOf name =
    resolve name >>= \case
        AModule iface _ _ -> pure (Documentation.headerOf iface)
        APrefix _ _ -> pure Nothing
        Things found -> do
            documented <- traverse (fmap (fmap concat) . Docs.docsOf . GHC.getName) found
            case concat <$> sequence documented of
                Left reason -> Catch.throwM (REPLFailure.NoDocumentation reason)
                Right [] -> pure Nothing
                Right docs -> pure (Just (Documentation.prose docs))

-- | What the session has bound or declared.
bindings :: GHC.Ghc [Name]
bindings = map (\thing -> Name (Just (Documentation.namespaceOfThing thing)) (Text.pack (GHC.getOccString (GHC.getName thing)))) <$> GHC.getBindings

-- | Takes a module, a value or a type out of the session's scope, in the namespaces the name says (all three for a name that says none, a string literal): a module's imports are removed; a value is taken out of the interpreter's table of loaded values too, which doesn't promise its memory back (compiled code of earlier statements that mention it, and whatever else the interpreter holds, may keep it); a type goes with its constructors, and its instances stay. What an import brings is in scope again by the import. A name that is none of these in the session is refused.
unscope :: Name -> GHC.Ghc ()
unscope name@Name{namespace, text} = do
    removed <- traverse (unscopeIn text) (maybe [minBound ..] pure namespace)
    Monad.unless (or removed) (Catch.throwM (REPLFailure.NothingToUnscope name))

unscopeIn :: Text -> Namespace -> GHC.Ghc Bool
unscopeIn text = \case
    Modules -> do
        context <- GHC.getContext
        let kept = filter (not . Imports.importsAny [text]) context
        Imports.setImports kept
        pure (length kept /= length context)
    Values -> dropThings \case GHC.AnId identifier -> called identifier; _ -> False
    Types -> dropThings \case
        GHC.ATyCon tyCon -> called tyCon
        GHC.AConLike (GHC.RealDataCon constructor) -> called (GHC.dataConTyCon constructor)
        _ -> False
  where
    called :: (GHC.NamedThing thing) => thing -> Bool
    called thing = Text.pack (GHC.getOccString thing) == text
    dropThings isDropped = do
        hscEnv <- GHC.getSession
        let interactive = GHC.hsc_IC hscEnv
            (dropped, kept) = List.partition isDropped (GHC.ic_tythings interactive)
            occurrences = map GHC.getOccName dropped
            -- An import's name is hidden as long as any binding of it, replaced ones too, is in the prompt's environment.
            withoutDropped = GHC.mkGlobalRdrEnv . filter ((`notElem` occurrences) . GHC.greOccName) . GHC.globalRdrEnvElts
            environment = GHC.ic_gre_cache interactive
        Monad.unless (null dropped) do
            MonadIO.liftIO (GHC.deleteFromLoadedEnv (GHC.hscInterp hscEnv) (map GHC.getName dropped))
            GHC.setSession hscEnv{GHC.hsc_IC = interactive{GHC.ic_tythings = kept, GHC.ic_gre_cache = environment{GHC.igre_prompt_env = withoutDropped (GHC.igre_prompt_env environment)}}}
            GHC.getContext >>= Imports.setImports
        pure (not (null dropped))

-- | The modules the session's scope imports.
imports :: GHC.Ghc [Name]
imports = map (Name (Just Modules) . Text.pack . GHC.moduleNameString . named) <$> GHC.getContext
  where
    named = \case
        GHC.IIDecl declaration -> GHC.unLoc (GHC.ideclName declaration)
        GHC.IIModule module_ -> module_
