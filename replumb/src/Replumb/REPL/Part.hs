{-# LANGUAGE Trustworthy #-}

-- | What a scope is made of: the part that each item of input made, and the settings it was compiled with. A host that keeps them can put a scope together again, with a definition as it was where something uses it, whatever has replaced it since.
module Replumb.REPL.Part (
    Part (origins),
    Origin,
    Shown,
    made,
    shown,
    byOrigin,
    names,
    instanceHeads,
    typesIn,
    shapes,
    mentions,
    include,
    forget,
    Settings (..),
    settings,
    set,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class qualified as MonadIO
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Builtin.Names qualified as GHC (mkInteractiveModule)
import GHC.Core.DataCon qualified as GHC (dataConOrigArgTys)
import GHC.Core.FVs qualified as GHC (orphNamesOfType)
import GHC.Core.FamInstEnv qualified as GHC (orphNamesOfFamInst)
import GHC.Core.InstEnv qualified as GHC (extendInstEnvList, filterInstEnv, identicalClsInstHead, instEnvElts, orphNamesOfClsInst)
import GHC.Core.TyCo.Rep qualified as GHC (scaledThing)
import GHC.Core.Type qualified as GHC (getTyVar_maybe, splitTyConApp_maybe)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Driver.Env qualified as GHC (hscInterp)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Monad qualified as GHC (modifySession)
import GHC.Generics qualified as Generics
import GHC.Linker.Loader qualified as GHC (Loader (..))
import GHC.Linker.Types qualified as GHC (LoaderState (..), filterLinkerEnv)
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..))
import GHC.Runtime.Eval.Types qualified as GHC (IcGlobalRdrEnv (..))
import GHC.Runtime.Interpreter.Types qualified as GHC (Interp (..))
import GHC.Types.DefaultEnv qualified as GHC (DefaultEnv)
import GHC.Types.FieldLabel qualified as GHC (FieldLabel (..))
import GHC.Types.Fixity.Env qualified as GHC (FixItem)
import GHC.Types.Id qualified as GHC (idDetails)
import GHC.Types.Id.Info qualified as GHC (IdDetails (..))
import GHC.Types.Name qualified as GHC (getOccString, isTcClsNameSpace, nameModule_maybe, nameNameSpace, nameOccName)
import GHC.Types.Name.Env qualified as GHC (extendNameEnvList, lookupNameEnv)
import GHC.Types.Name.Occurrence qualified as GHC (isDerivedOccName)
import GHC.Types.Name.Reader qualified as GHC (GlobalRdrElt, extendGlobalRdrEnv, globalRdrEnvElts, greName, mkGlobalRdrEnv, shadowNames)
import GHC.Types.Name.Set qualified as GHC (NameSet, nameSetElemsStable)
import GHC.Types.TyThing qualified as GHC (tyThingLocalGREs)
import GHC.Unit.Types qualified as GHC (isInteractiveModule)
import GHC.Utils.Outputable qualified as GHC (showPprUnsafe)
import Replumb.Haskell (Name (..), Namespace (..))
import Replumb.Internal.REPL.Docs qualified as Docs
import Replumb.Internal.REPL.Extensions qualified as Extensions
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.Internal.REPL.Types qualified as Types
import Text.Read (readMaybe)

-- | The module that GHC compiled an item as, which no other item of the REPL's scopes was.
newtype Origin = Origin Int
    deriving (Eq, Ord, Show)

-- | The names of each origin that are in scope: constructors, fields and methods too, and not those that a later item has replaced. A name can have several origins where records share a field.
type Shown = Map.Map Origin (Set.Set Name)

-- | What an item of input made. It is good in every scope of the REPL.
data Part = Part
    { origins :: Set.Set Origin
    , things :: [GHC.TyThing]
    , classes :: [GHC.ClsInst]
    , families :: [GHC.FamInst]
    , fixities :: [(GHC.Name, GHC.FixItem)]
    , defaults :: Maybe GHC.DefaultEnv
    -- ^ Of an item that made nothing else, as a @default@ declaration doesn't.
    , types :: Shown
    }

-- | What both items made.
instance Semigroup Part where
    earlier <> later = Part{origins = earlier.origins <> later.origins, things = later.things <> earlier.things, classes = later.classes <> earlier.classes, families = later.families <> earlier.families, fixities = earlier.fixities <> later.fixities, defaults = later.defaults <|> earlier.defaults, types = Map.unionWith Set.union earlier.types later.types}

instance Monoid Part where
    mempty = Part{origins = Set.empty, things = [], classes = [], families = [], fixities = [], defaults = Nothing, types = Map.empty}

originOf :: GHC.Name -> Maybe Origin
originOf name = do
    module_ <- GHC.nameModule_maybe name
    if GHC.isInteractiveModule module_ then Origin <$> (readMaybe =<< List.stripPrefix "Ghci" (GHC.moduleNameString (GHC.moduleName module_))) else Nothing

-- | What the item that was compiled as the module of this number made of the scope, given the scope after it.
made :: Int -> GHC.InteractiveContext -> Part
made number context = Part{origins, things, classes, families, fixities, defaults = if null things && null classes && null families then Just (GHC.ic_default context) else Nothing, types}
  where
    origins = Set.singleton (Origin number)
    isOurs :: (GHC.NamedThing thing) => thing -> Bool
    isOurs = maybe False (`Set.member` origins) . originOf . GHC.getName
    things = filter isOurs (GHC.ic_tythings context)
    classes = filter isOurs (GHC.instEnvElts (fst (GHC.ic_instances context)))
    families = filter isOurs (snd (GHC.ic_instances context))
    types = Map.unionsWith Set.union [named (GHC.orphNamesOfType (GHC.idType identifier)) | GHC.AnId identifier <- things]
    fixities = [(name, fixity) | element <- elementsOf things, let name = GHC.greName element, Just fixity <- [GHC.lookupNameEnv (GHC.ic_fix_env context) name]]

elementsOf :: [GHC.TyThing] -> [GHC.GlobalRdrElt]
elementsOf things = concatMap GHC.tyThingLocalGREs (filter (not . comesWithItsOwner) things)
  where
    comesWithItsOwner = \case
        GHC.AnId identifier -> case GHC.idDetails identifier of
            GHC.RecSelId{} -> True
            GHC.ClassOpId{} -> True
            _ -> False
        _ -> False

nameOf :: GHC.Name -> Name
nameOf name = Name{namespace = Just (if GHC.isTcClsNameSpace (GHC.nameNameSpace name) then Types else Values), text = Text.pack (GHC.getOccString name)}

-- | Of these names, those that earlier input made.
byOrigin :: [GHC.Name] -> Shown
byOrigin found = Map.fromListWith Set.union [(origin, Set.singleton (nameOf name)) | name <- found, not (GHC.isDerivedOccName (GHC.nameOccName name)), Just origin <- [originOf name]]

-- | What input has in scope of what earlier input made.
shown :: GHC.InteractiveContext -> Shown
shown = byOrigin . map GHC.greName . GHC.globalRdrEnvElts . GHC.igre_prompt_env . GHC.ic_gre_cache

-- | All that it can bring into scope.
names :: Part -> Shown
names part = byOrigin (map GHC.greName (elementsOf part.things))

-- | For each instance, what it is of: the class or family and the types that earlier input made. Code can only use an instance if it has a use of all of these.
instanceHeads :: Part -> [Set.Set Origin]
instanceHeads part = map (Map.keysSet . named) (map GHC.orphNamesOfClsInst part.classes <> map GHC.orphNamesOfFamInst part.families)

named :: GHC.NameSet -> Shown
named = byOrigin . GHC.nameSetElemsStable

-- | The types and classes that earlier input made, in the types of its values.
typesIn :: Part -> Shown
typesIn = (.types)

-- | For each value, the constructors and fields of all that its type is made of: a value's bytes don't say them, and mean something else once they have changed.
shapes :: Part -> Map.Map Text Text
shapes part = Map.fromList [(Text.pack (GHC.getOccString identifier), shape (GHC.idType identifier)) | GHC.AnId identifier <- part.things]

shape :: GHC.Type -> Text
shape type_ = Text.unlines (rendered type_ : Map.elems (go Map.empty (Types.constructorsIn type_)))
  where
    go known = \case
        [] -> known
        constructor : rest
            | Map.member (full constructor) known -> go known rest
            | otherwise -> go (Map.insert (full constructor) (described constructor) known) (concatMap Types.constructorsIn (concatMap arguments (GHC.tyConDataCons constructor)) <> rest)
    described constructor = Text.unwords (full constructor : [Text.unwords (Text.pack (GHC.getOccString made_) : map (Text.pack . GHC.getOccString . GHC.flSelector) (GHC.dataConFieldLabels made_) <> map rendered (arguments made_)) | made_ <- GHC.tyConDataCons constructor])
    arguments = map GHC.scaledThing . GHC.dataConOrigArgTys
    full = Text.pack . GHC.getOccString
    rendered inner = case GHC.splitTyConApp_maybe inner of
        Just (constructor, types) -> "(" <> Text.unwords (full constructor : map rendered types) <> ")"
        Nothing -> maybe "_" (Text.pack . GHC.getOccString) (GHC.getTyVar_maybe inner)

-- | The identifiers and operators of code, those in its strings too: @typeOf "name"@ and an interpolation name there what they need.
mentions :: Text -> Set.Set Text
mentions = Set.fromList . map (Text.dropWhile (== '\'')) . filter (Text.any (\character -> kind character /= Separator)) . Text.groupBy (\a b -> kind a == kind b)
  where
    kind character
        | Char.isAlphaNum character || character `elem` ("_'" :: String) = Identifier
        | character `notElem` ("()[]{},;\"`" :: String) && (Char.isSymbol character || Char.isPunctuation character) = Operator
        | otherwise = Separator

data Kind = Identifier | Operator | Separator
    deriving (Eq)

-- | Puts the part into the scope: its instances, and of its names these, which replace those there.
include :: Set.Set Name -> Part -> GHC.Ghc ()
include wanted part = do
    GHC.modifySession \env ->
        let context = GHC.hsc_IC env
            cache = GHC.ic_gre_cache context
            elements = [element | element <- elementsOf part.things, nameOf (GHC.greName element) `Set.member` wanted]
            prompt = foldl' GHC.extendGlobalRdrEnv (GHC.shadowNames True (GHC.igre_prompt_env cache) (GHC.mkGlobalRdrEnv elements)) elements
            (classes, families) = GHC.ic_instances context
            replaced instance_ = any (GHC.identicalClsInstHead instance_) part.classes
         in env
                { GHC.hsc_IC =
                    context
                        { GHC.ic_tythings = part.things <> filter ((`notElem` map GHC.getName part.things) . GHC.getName) (GHC.ic_tythings context)
                        , GHC.ic_gre_cache = cache{GHC.igre_prompt_env = prompt}
                        , GHC.ic_instances = (GHC.extendInstEnvList (GHC.filterInstEnv (not . replaced) classes) part.classes, part.families <> filter ((`notElem` map GHC.getName part.families) . GHC.getName) families)
                        , GHC.ic_fix_env = GHC.extendNameEnvList (GHC.ic_fix_env context) part.fixities
                        , GHC.ic_default = Maybe.fromMaybe (GHC.ic_default context) part.defaults
                        }
                }
    GHC.getContext >>= Imports.setImports

-- | Drops what items of these origins made from the scope and the interpreter, and their documentation: what is compiled from now on can't use it, in any scope.
forget :: Set.Set Origin -> GHC.Ghc ()
forget gone = do
    env <- GHC.getSession
    let context = GHC.hsc_IC env
        (classes, families) = GHC.ic_instances context
        stays :: (GHC.NamedThing thing) => thing -> Bool
        stays = maybe True (`Set.notMember` gone) . originOf . GHC.getName
        things = filter stays (GHC.ic_tythings context)
        instances = GHC.filterInstEnv stays classes
        familyInstances = filter stays families
    MonadIO.liftIO do
        -- Unevaluated, these would hold on to what they are without.
        _ <- Exception.evaluate (length things)
        _ <- Exception.evaluate instances
        _ <- Exception.evaluate (length familyInstances)
        MVar.modifyMVar_ (GHC.loader_state (GHC.interpLoader (GHC.hscInterp env))) (traverse \state -> (\linked -> state{GHC.linker_env = linked}) <$> Exception.evaluate (GHC.filterLinkerEnv stays (GHC.linker_env state)))
    GHC.setSession env{GHC.hsc_IC = context{GHC.ic_tythings = things, GHC.ic_instances = (instances, familyInstances)}}
    Docs.forget [GHC.mkInteractiveModule (show number) | Origin number <- Set.toList gone]

-- | What input is compiled with: the imports, as code writes them, and the flags of the language extensions that aren't as they were when the REPL started.
data Settings = Settings {imports :: [Text], extensions :: [Text]}
    deriving (Eq, Ord, Show, Generics.Generic)

-- | Those of the scope.
settings :: GHC.Ghc Settings
settings = do
    context <- GHC.hsc_IC <$> GHC.getSession
    started <- Extensions.interactiveFlags <$> GHC.getSessionDynFlags
    let now = EnumSet.toList (GHC.extensionFlags (GHC.ic_dflags context))
        before = EnumSet.toList (GHC.extensionFlags started)
    pure
        Settings
            { imports = [Text.pack (GHC.showPprUnsafe declaration) | GHC.IIDecl declaration <- GHC.ic_imports context]
            , extensions = map Text.pack (["-X" <> Extensions.flagName extension | extension <- now List.\\ before] <> ["-XNo" <> Extensions.flagName extension | extension <- before List.\\ now])
            }

-- | Has input compiled with these. An import that GHC doesn't take is returned with why, and imports only those of its names that the module still has.
set :: Settings -> GHC.Ghc [(Text, Catch.SomeException)]
set Settings{imports, extensions} = do
    logger <- GHC.getLogger
    started <- Extensions.interactiveFlags <$> GHC.getSessionDynFlags
    (flags, _, _) <- GHC.parseDynamicFlags logger started (map (GHC.noLoc . Text.unpack) extensions)
    GHC.setInteractiveDynFlags flags
    checked <- traverse (\text -> either (\why -> ([(text, why)], Nothing)) (fmap Just) <$> Catch.try (GHC.parseImportDecl (Text.unpack text) >>= available text)) imports
    concatMap fst checked <$ Imports.setImports [GHC.IIDecl declaration | (_, Just declaration) <- checked]
  where
    available text declaration =
        importing declaration >>= \case
            Right () -> pure ([], declaration)
            Left why -> case GHC.ideclImportList declaration of
                Just (GHC.Exactly, items) -> do
                    let only some = declaration{GHC.ideclImportList = Just (GHC.Exactly, some <$ items)}
                    found <- Monad.filterM (fmap (either (const False) (const True)) . importing . only . pure) (GHC.unLoc items)
                    ([(text, why)], only found) <$ (importing (only found) >>= either Catch.throwM pure)
                _ -> Catch.throwM why
    importing :: GHC.ImportDecl GHC.GhcPs -> GHC.Ghc (Either Catch.SomeException ())
    importing declaration = Catch.try (Imports.setImports [GHC.IIDecl declaration])
