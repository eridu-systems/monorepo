-- | Modules that the session can see but its scope doesn't import: a query that qualifies a name with one imports it for its own duration.
module Replumb.Internal.REPL.Unimported (
    Exports,
    newExports,
    forgetExports,
    installExports,
    primeExports,
    primedExports,
    visibleModules,
    importingQualifiers,
    qualifiers,
) where

import Control.Exception qualified as Exception
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.Char qualified as Char
import Data.Data qualified as Data
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.Config.Parser qualified as GHC (initParserOpts)
import GHC.Driver.Env qualified as GHC (hsc_units)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Main qualified as GHC (hscGetModuleInterface)
import GHC.Parser.Lexer qualified as GHC (ParserOpts)
import GHC.Types.Name qualified as GHC (getOccString, nameModule_maybe)
import GHC.Types.Name.Cache qualified as GHC (initNameCache)
import GHC.Unit.Env qualified as GHC (UnitEnv (..))
import GHC.Unit.External qualified as GHC (initExternalUnitCache)
import GHC.Unit.State qualified as GHC (listVisibleModuleNames)
import GHC.Unit.Types qualified as GHC (unitString)
import Replumb.Internal.Quotation (expandQuotations)
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.Internal.Search.Index qualified as Index
import Replumb.Internal.Search.Interface qualified as Interface

-- | The modules the session can import, those of its packages and its own.
visibleModules :: GHC.Ghc (Set.Set Text.Text)
visibleModules = do
    packaged <- GHC.listVisibleModuleNames . GHC.hsc_units <$> GHC.getSession
    local <- GHC.mgModSummaries <$> GHC.getModuleGraph
    pure (Set.fromList (Text.pack . GHC.moduleNameString <$> packaged <> (GHC.ms_mod_name <$> local)))

-- | Runs the action with every visible module among the tree's 'qualifiers' imported qualified, if the scope doesn't have it so; the scope is as it was after.
importingQualifiers :: (Data.Data node) => node -> GHC.Ghc a -> GHC.Ghc a
importingQualifiers node action = do
    options <- GHC.initParserOpts <$> GHC.getInteractiveDynFlags
    visible <- visibleModules
    Imports.withQualified (Set.toList (Set.intersection (qualifiers options node) visible)) action

-- | The modules that the syntax tree qualifies names with (@Merkavah.Alarm.recurringAlarm@), in the interpolations of its quotations too, and qualified @do@s.
qualifiers :: (Data.Data node) => GHC.ParserOpts -> node -> Set.Set Text.Text
qualifiers options = moduleNames . fst . expandQuotations options
  where
    moduleNames :: (Data.Data node) => node -> Set.Set Text.Text
    moduleNames node
        | Just name <- Data.cast node = case name of
            GHC.Qual module_ _ -> named module_
            _ -> Set.empty
        | Just module_ <- Data.cast node = named module_
        | otherwise = Set.unions (Data.gmapQ moduleNames node)
    named = Set.singleton . Text.pack . GHC.moduleNameString

-- | How the index of what the visible modules export, which 'Index.search' searches, is had, once it is made: from memory, or read from its file for each search. Reading every module's interface takes seconds and leaves the heap hundreds of megabytes larger, so it is done once, by 'primeExports', which reads them with an external package state and a name cache of their own that are dropped after, and it is kept until 'forgetExports'.
newtype Exports = Exports (IORef.IORef (Maybe (IO Index.Index)))

-- | An index that is yet to be made.
newExports :: IO Exports
newExports = Exports <$> IORef.newIORef Nothing

-- | Drops the index, as the modules the session sees have changed.
forgetExports :: Exports -> IO ()
forgetExports (Exports ref) = IORef.writeIORef ref Nothing

-- | Makes the index that the action gives the one that is searched, as if it had been made here. The action runs for each search.
installExports :: Exports -> IO Index.Index -> IO ()
installExports (Exports ref) = IORef.writeIORef ref . Just

-- | The index, if it has been made.
primedExports :: Exports -> IO (Maybe Index.Index)
primedExports (Exports ref) = IORef.readIORef ref >>= sequence

-- | The index, made if it isn't: the interfaces of the visible modules, and of the modules that define what they only re-export.
primeExports :: Exports -> GHC.Ghc Index.Index
primeExports exports =
    MonadIO.liftIO (primedExports exports) >>= \case
        Just index -> pure index
        Nothing -> do
            visible <- visibleModules
            names <- MonadIO.liftIO (GHC.initNameCache 'x' [])
            session <- GHC.getSession
            let reading = session{GHC.hsc_NC = names}
            found <- Maybe.catMaybes <$> traverse (visibleContribution reading) (Set.toList visible)
            let exporting = Map.fromListWith (<>) [(name, [module_]) | (module_, made) <- found, name <- made.exported]
                declaredHere = Set.fromList [declared.name | (_, made) <- found, declared <- made.declared]
                missing = Map.fromListWith Set.union [(defining, Set.singleton name) | name <- Map.keys exporting, not (name `Set.member` declaredHere), Just defining <- [GHC.nameModule_maybe name]]
            elsewhere <- Maybe.catMaybes <$> traverse (definingContribution reading) (Map.toList missing)
            let contributions = map snd found <> elsewhere
                entities =
                    [ Index.Entity{name = Text.pack (GHC.getOccString name), moduleName = shortest (Map.findWithDefault [] name exporting), description}
                    | made <- contributions
                    , Interface.Declared{name, description} <- made.declared
                    , name `Map.member` exporting
                    ]
                instances = Map.fromListWith Set.union [(cls, Set.singleton head_) | made <- contributions, (cls, head_) <- made.instances]
                index = Index.build (Map.fromList (Interface.builtinSynonyms <> concatMap (.synonyms) contributions)) instances entities
            MonadIO.liftIO (Exception.evaluate index >>= installExports exports . pure)
            pure index
  where
    shortest modules = Maybe.fromMaybe "" (Maybe.listToMaybe (List.sortOn Index.moduleOrder modules))
    visibleContribution session module_ =
        Catch.try (GHC.findQualifiedModule GHC.NoPkgQual (GHC.mkModuleName (Text.unpack module_))) >>= \case
            Right found | not (compilerUnit found) -> fmap (module_,) <$> contributionOf session Nothing found
            Right _ -> pure Nothing
            Left (_ :: Catch.SomeException) -> pure Nothing
    definingContribution session (defining, needed)
        | theCompiler defining = pure Nothing
        | otherwise = contributionOf session (Just needed) defining
    contributionOf session needed module_ =
        Catch.try (MonadIO.liftIO (readInterface session module_ >>= \iface -> Exception.try (Interface.evaluated (Interface.contribution needed iface)) >>= either (\(_ :: Exception.SomeException) -> Interface.evaluated (Interface.exportsOnly iface)) pure)) <&> \case
            Right made -> Just made
            Left (_ :: Catch.SomeException) -> Nothing
    readInterface session module_ = do
        fresh <- GHC.initExternalUnitCache
        GHC.hscGetModuleInterface session{GHC.hsc_unit_env = (GHC.hsc_unit_env session){GHC.ue_eps = fresh}} module_
    compilerUnit found = "ghc-" `List.isPrefixOf` GHC.unitString (GHC.moduleUnit found)
    theCompiler found = "ghc-" `List.isPrefixOf` GHC.unitString (GHC.moduleUnit found) && any Char.isDigit (take 1 (drop 4 (GHC.unitString (GHC.moduleUnit found))))
